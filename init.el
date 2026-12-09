;;; init.el --- Yet another Emacs config (Vertico version)  -*- lexical-binding: t; -*-
;; Time-stamp: <2026-12-09 12:58:03 gongzhitaao>

;;; Commentary:
;; me/xxx: mostly interactive functions, may be executed with M-x or keys
;; me--xxx: internal helper functions, not called directly by user
;; me-xxx: custom variables
;;
;; This is a Vertico-based configuration, using straight.el for package management.
;; To use: emacs -Q -l ~/.config/emacs/init.el

;;; Code:

;;; * Variables

(defconst me-emacs-config-dir "~/.config/emacs" "My Emacs directory.")
(defconst me-emacs-data-dir "~/.local/share/emacs" "Emacs data directory.")
(defconst me-emacs-cache-dir "~/.cache/emacs" "Directory for temporary files.")
(unless (file-exists-p me-emacs-cache-dir)
  (mkdir me-emacs-cache-dir t))

(setq user-emacs-directory (file-name-as-directory me-emacs-cache-dir))

(defconst me-keylog (file-name-as-directory (file-name-concat me-emacs-data-dir "keylog"))
  "The file path that Logs every key stroke in my EMACS.")
(unless (file-exists-p me-keylog)
  (mkdir me-keylog t))

(setq custom-file (file-name-concat me-emacs-config-dir "custom.el"))


;; The ~/.config/emacs/lisp contains some configs that don't fit in here,
;; because it is site-specific or it contains sensitive information.  These
;; configs will not go into the public git repo.
(add-to-list 'load-path (file-name-as-directory
                         (file-name-concat me-emacs-config-dir "lisp")))

(defun me--remove-gui-elements ()
  "Remove the menu bar, tool bar and scroll bars."
  (tool-bar-mode -1)
  (menu-bar-mode -1)
  (scroll-bar-mode -1)
  (tooltip-mode -1))

(defvar hide-mode-line nil)
(define-minor-mode hidden-mode-line-mode
  "Minor mode to hide the mode-line in all buffers."
  :init-value nil
  :global t
  :variable hidden-mode-line-mode
  (if hidden-mode-line-mode
      (setq hide-mode-line (default-value 'mode-line-format)
            mode-line-format nil)
    (setq-default mode-line-format hide-mode-line)
    (setq hide-mode-line nil))
  (force-mode-line-update t)
  ;; Apparently force-mode-line-update is not always enough to
  ;; redisplay the mode-line
  (redraw-display)
  (when (and (called-interactively-p 'interactive)
             hidden-mode-line-mode)
    (run-with-idle-timer
     0 nil 'message
     (concat "Hidden Mode Line Mode enabled.  "
             "Use M-x hidden-mode-line-mode to make the mode-line appear."))))

(defvar file-name-handler-alist-original file-name-handler-alist)
(defun me--pre-emacs-startup ()
  "Adjust some settings to make the startup more smooth."

  ;; set to 100Mib for startup
  (setq gc-cons-threshold (* 100 1024 1024))

  (setq file-name-handler-alist nil)

  (me--remove-gui-elements)
  (hidden-mode-line-mode))

(me--pre-emacs-startup)

(defun me--post-emacs-startup ()
  "Cleanup after EMACS startup."

  ;; reset to 150MiB
  (setq gc-cons-threshold (* 150 1024 1024))

  (setq file-name-handler-alist file-name-handler-alist-original)
  (makunbound 'file-name-handler-alist-original)
  (menu-bar-mode 1))

(add-hook 'emacs-startup-hook #'me--post-emacs-startup)

;;; * Package manager

(setq straight-base-dir me-emacs-cache-dir)

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(setq load-prefer-newer t)

(straight-use-package 'use-package)

(use-package straight
  :custom
  ( straight-use-package-by-default t)
  ( straight-built-in-pseudo-packages
    '(
      ;; keep-sorted begin
      abbrev
      appt
      autorevert
      bookmark
      calendar
      comp
      delsel
      dired
      eglot
      eldoc
      files
      ibuf-ext
      ibuffer
      image-mode
      imenu
      mail-conf
      message
      oc
      octave
      org-agenda
      org-capture
      org-clock
      org-conf
      org-habit
      org-id
      org-num
      org-refile
      org-src
      org-timer
      outline
      ox
      ox-beamer
      ox-bibtex
      ox-extra
      ox-html
      ox-latex
      pdf-view
      python
      re-builder
      recentf
      repeat
      rfn-eshadow
      savehist
      saveplace
      select
      sendmail
      server
      simple
      solar
      sort
      subword
      term
      time
      tramp
      uniquify
      which-key
      whitespace
      ;; keep-sorted end
      )))

(use-package delight)
(use-package bind-key)

;; Load straight's transient early so its build path precedes Emacs's
;; built-in transient on `load-path', otherwise magit emits an emergency
;; warning about transient < 0.13.
(use-package transient)

;; I received warning about org version mismatch.  One of the suggestion is to
;; load the desired org version right after straight.  So I moved all org related
;; config into a separate file and load them here.
(use-package org-conf
  :load-path "~/.config/emacs/lisp")

;;; * Global key bindings

(global-set-key (kbd "C-'") #'imenu-list-smart-toggle)
(global-set-key (kbd "C-;") #'comment-or-uncomment-region)
(global-set-key (kbd "C-J") #'me/join-next-line)
(global-set-key (kbd "C-z") #'delete-other-windows)

(global-set-key (kbd "M-<delete>") #'kill-word)

;; Resize the selected window with the arrow keys; `repeat-mode' keeps
;; the map active so bare <up>/<down>/<left>/<right> chain after C-x w.
(defvar-keymap me-window-resize-repeat-map
  :doc "Resize the selected window; repeatable via `repeat-mode'."
  :repeat t
  "<up>"    #'enlarge-window
  "<down>"  #'shrink-window
  "<left>"  #'shrink-window-horizontally
  "<right>" #'enlarge-window-horizontally)

(keymap-set ctl-x-map "w" me-window-resize-repeat-map)

;;; ** FN keys

(global-set-key (kbd "<f6>") #'calendar)
;; f10 -- menu

;;; ** Remap

(global-set-key [remap copy-rectangle-as-kill] #'me/copy-rectangle-as-kill)
(global-set-key [remap isearch-backward]       #'isearch-backward-regexp)
(global-set-key [remap isearch-forward]        #'isearch-forward-regexp)
(global-set-key [remap list-buffers]           #'ibuffer)
(global-set-key [remap switch-to-buffer]       #'consult-buffer)
(global-set-key [remap yank-pop]               #'consult-yank-pop)

;;; ** User key C-c

;; = -- align-regex
;; a -- agent-shell (AI agent over ACP)
;; b -- citar (bibliography)
;; c -- claude-code
;; d -- drag-stuff-mode
;; e -- custom editing shortcuts
;; f -- dirvish
;; m -- multiple cursors
;; n -- org roam
;; o -- org-mode related
;; s -- smartparens

(use-package drag-stuff
  :bind ("C-c d" . drag-stuff-mode)
  :delight (drag-stuff-mode " ")
  :config (drag-stuff-define-keys))

(bind-keys :prefix-map me-editing-command-map
           :prefix "C-c e"
           ("2"   . me/double-space-after-dot)
           ("c"   . set-buffer-file-coding-system)
           ("d"   . delete-duplicate-lines)
           ("M-w" . me/copy-region-escaped)
           ("s l" . sort-lines)
           ("s L" . sort-fields)
           ("s s" . me/sort-symbols)
           ("s w" . me/sort-words)
           ("S"   . me/sudo-edit)
           ("v"   . add-file-local-variable)
           ("V"   . add-file-local-variable-prop-line))

(use-package multiple-cursors
  :bind (:prefix-map me-multiple-cursors-command-map
         :prefix "C-c m"
         ("C-a" . mc/edit-beginnings-of-lines)
         ("C-e" . mc/edit-ends-of-lines)
         ("a"   . mc/mark-all-like-this-dwim)
         ("l"   . mc/edit-lines)
         ("i n" . mc/insert-numbers)
         ("i l" . mc/insert-letters))
  :custom
  ( mc/list-file (file-name-concat me-emacs-cache-dir "mc-lists.el")))

(bind-keys :prefix-map me-org-command-map
           :prefix "C-c o"
           ("a"   . org-agenda)
           ("c"   . org-capture)
           ("e"   . me/org-ref-open-entry)
           ("h"   . me/org-custom-id-get-create-hash)
           ("H"   . me/org-custom-id-get-create-hash-all)
           ("i"   . me/org-custom-id-get-create)
           ("I"   . me/org-custom-id-get-create-all)
           ("n"   . me/org-ref-open-note)
           ("p"   . me/org-ref-open-pdf)
           ("s"   . me/org-sort-orgref-citation-list-by-year))

;;; ** Meta key M-

;; M-a backward-sentence
;; M-b backward-word
;; M-c capitalize-word
;; M-d kill-word
;; M-e forward-sentence
;; M-f forward-word
;; M-h mark-paragraph
;; M-i tab-to-tab-stop
;; M-k kill-sentence
;; M-l downcase-word
;; M-m back-to-indentation
;; M-q fill-paragraph
;; M-r move-to-window-line-top-bottom
;; M-s search
;; M-t transpose-word
;; M-u upcase-word
;; M-v scroll-down
;; M-w kill-ring-save
;; M-x execute-extended-command
;; M-y consult-yank-pop
;; M-z zap-to-char

(global-set-key (kbd "M-/") #'dabbrev-completion)
(global-set-key (kbd "M-<down>")  #'sp-down-sexp)
(global-set-key (kbd "M-<left>")  #'sp-backward-sexp)
(global-set-key (kbd "M-<right>") #'sp-forward-sexp)
(global-set-key (kbd "M-<up>")    #'sp-up-sexp)

;;; *** M-s search

;; M-s g consult-ripgrep
;; M-s h highlight-xxx
;; M-s q vr/query-replace
;; M-s o consult-line
;; M-s s consult-line

(use-package repeat
  :config (repeat-mode))

;;; * General helpers

(defun me--ad-with-region-or-line (orig-fun &rest args)
  "Advice added around ORIG-FUN with ARGS to operate on line or region."
  (if (region-active-p)
      (progn
        (apply orig-fun args)
        (message "Region action"))
    (let ((bol (+ (line-beginning-position) (current-indentation)))
          (eol (line-end-position)))
      (save-excursion
        (push-mark bol)
        (goto-char eol)
        (apply orig-fun (list bol eol (nth 2 args))))
      (message "Line action"))))

(defun me-with-region-or-line (func &optional remove)
  "Call FUNC on region if region is active, otherwise line.
If not REMOVE, add advice to FUNC, i.e., when called with no
active region, call FUNC on current line.  Otherwise remove
advice."
  (if remove
      (advice-remove func #'me--ad-with-region-or-line)
    (advice-add func :around #'me--ad-with-region-or-line)))

(me-with-region-or-line #'comment-or-uncomment-region)
(me-with-region-or-line #'kill-ring-save)

(defun me/sudo-edit (&optional arg)
  "Edit file as root.

With a prefix ARG prompt for a file to visit.  Will also prompt
for a file to visit if current buffer is not visiting a file."
  (interactive "P")
  (if (or arg (not buffer-file-name))
      (find-file (concat "/sudo:root@localhost:"
                         (read-file-name "Find file (root): ")))
    (find-alternate-file (concat "/sudo:root@localhost:"
                                 buffer-file-name))))

(defun me/join-next-line (&optional arg)
  "Join this line with next line.  ARG passed to `delete-indentation'.

Convenient extension to `delete-indentation' which joins this
line with previous line."
  (interactive "P")
  (save-excursion
    (forward-line)
    (delete-indentation arg)))

(defun me/sort-words (reverse beg end)
  "Sort words (REVERSE if negative) in region (BEG, END) alphabetically.

Prefixed with negative \\[universal-argument], sorts in reverse.
The variable `sort-fold-case' determines whether alphabetic case
affects the sort order.  See `sort-regexp-fields'.
<https://www.emacswiki.org/emacs/SortWords>"
  (interactive "*P\nr")
  (sort-regexp-fields reverse "\\w+" "\\&" beg end))

(defun me/sort-symbols (reverse beg end)
  "Sort symbols (REVERSE if negative) in region (BEG, END)
alphabetically.  See `sort-words'."
  (interactive "*P\nr")
  (sort-regexp-fields reverse "\\(\\sw\\|\\s_\\)+" "\\&" beg end))

(defun me/double-space-after-dot (beg end)
  "Exactly two spaces after dot in region (BEG, END).

I use `sentence-end-double-space', thus I need a way to replace
all '.<space>' with '.<space><space>'."
  (interactive "*r")
  (save-excursion
    (save-restriction
      (narrow-to-region beg end)
      (goto-char (point-min))
      (let ((old "\\.[[:blank:]]+")
            (new ".  "))
        (while (re-search-forward old nil t)
          (replace-match new))))))

(defun me/copy-region-escaped (beg end)
  "Copy buffer between BEG and END."
  (interactive "r")
  (save-excursion
    (save-restriction
      (narrow-to-region beg end)
      (let ((str (buffer-substring-no-properties beg end))
            (print-escape-newlines t))
        (kill-new (prin1-to-string str)))))
  (setq deactivate-mark t)
  nil)

(defun me/copy-rectangle-as-kill (start end)
  "Do `copy-rectangle-as-kill' in START and END, also save to system clipboard."
  (interactive "r")
  (call-interactively #'copy-rectangle-as-kill)
  (with-temp-buffer
    (yank-rectangle)
    (delete-trailing-whitespace)
    (kill-new (buffer-string))))

;;; * Appearance

(blink-cursor-mode 0)

;; Internal padding between the frame's content and its edges.
(add-to-list 'default-frame-alist '(internal-border-width . 10))
(set-frame-parameter nil 'internal-border-width 10)

(setq visible-bell t)
(setq inhibit-startup-message t
      resize-mini-windows t)

(defun me--set-title-bar()
  "Update title bar."
  (let* ((date (format-time-string "%Y-%m-%d %a"))
         (filepath (or buffer-file-name dired-directory (buffer-name)))
         (hostname (concat "@" (or (file-remote-p filepath 'host) "localhost")))
         (separator (make-string 8 ? )))
    (string-join `(,date ,hostname ,filepath) separator)))
(setq frame-title-format '((:eval (me--set-title-bar))))

;; Center the editing content.
(use-package writeroom-mode
  :custom
  ( writeroom-fringes-outside-margins nil)
  ( writeroom-fullscreen-effect nil)
  ( writeroom-major-modes
    '( prog-mode conf-mode dired-mode Info-mode calendar-mode text-mode
       org-agenda-mode bibtex-mode bookmark-bmenu-mode
       notmuch-show-mode help-mode agent-shell-mode))
  ( writeroom-maximize-window nil)
  ( writeroom-mode-line t)
  ( writeroom-use-derived-modes t)
  ( writeroom-width 100)

  :config
  (global-writeroom-mode))

;; Select interesting regions
(use-package expand-region
  :bind ("C-=" . #'er/expand-region))

(use-package smartparens
  :delight
  :config
  (require 'smartparens-config)

  (bind-keys
   ("M-S-<backspace>" . sp-backward-unwrap-sexp)
   ("M-S-<delete>"    . sp-unwrap-sexp)
   :prefix-map smartparens-mode-map
   :prefix "C-c s"
   ("<backspace>"   . sp-splice-sexp-killing-backward)
   ("<delete>"      . sp-splice-sexp-killing-forward)
   ("<left>"        . sp-backward-slurp-sexp)
   ("<right>"       . sp-forward-slurp-sexp)
   ("a"             . sp-beginning-of-sexp)
   ("b"             . sp-backward-sexp)
   ("C-<left>"      . sp-forward-barf-sexp)
   ("C-<right>"     . sp-backward-barf-sexp)
   ("D"             . sp-backward-down-sexp)
   ("d"             . sp-down-sexp)
   ("e"             . sp-end-of-sexp)
   ("E"             . sp-up-sexp)
   ("f"             . sp-forward-sexp)
   ("k"             . sp-kill-sexp)
   ("K"             . sp-backward-kill-sexp)
   ("n"             . sp-next-sexp)
   ("p"             . sp-previous-sexp)
   ("r"             . sp-rewrap-sexp)
   ("s"             . sp-split-sexp)
   ("t"             . sp-transpose-sexp)
   ("w"             . sp-copy-sexp))

  (smartparens-global-mode)
  (show-smartparens-global-mode)

  (setq sp-highlight-pair-overlay nil
        sp-cancel-autoskip-on-backward-movement nil)

  (sp-with-modes
   '(tex-mode plain-tex-mode latex-mode LaTeX-mode)
   (sp-local-tag "i" "\"<" "\">")
   (sp-local-tag "i" "\\|" "\\|")
   (sp-local-tag "i" "\\[" "\\]"))

  (sp-local-pair '(org-mode) "\\[" "\\]")
  (sp-local-pair '(emacs-lisp-mode lisp-mode lisp-interaction-mode) "`" "'")
  (sp-local-pair '(emacs-lisp-mode lisp-mode lisp-interaction-mode) "`"
                 nil :when '(sp-in-string-p))
  (sp-local-pair '(emacs-lisp-mode lisp-mode lisp-interaction-mode) "'"
                 nil :actions nil))

;; delight

(delight
 '((abbrev-mode nil t)
   (buffer-face-mode nil face-remap)
   (auto-fill-function " " t)
   (global-subword-mode nil subword)
   (isearch-mode " " t)
   (subword-mode nil subword)
   (view-mode " " view)))

;;; ** Fonts

(defconst me-default-font-height 160 "The default font height.")

(defconst me-variable-pitch-font-height (+ me-default-font-height 10)
  "Font height for variable-pitch (prose) faces.
Derived from `me-default-font-height' with a bump: Iosevka's
proportional faces (Aile/Etoile) have a shorter x-height and read small
at the same nominal size as the monospace default, so prose needs a
touch more to match the surrounding fixed-pitch code visually.")

(defun me/reset-font-size ()
  "Manually reset all font size."
  (interactive)
  (set-face-attribute 'default nil
                      ;; :family "Iosevka SS09"
                      :family "Maple Mono NF CN"
                      :weight 'light
                      :height me-default-font-height)

  (set-face-attribute 'variable-pitch nil
                      ;; Grotesque sans for prose body -- a free stand-in for
                      ;; Claude's "Styrene".  Paired with a display serif on
                      ;; org headlines (see org-conf.el) for the artifact look.
                      ;; Alternatives installed: "Cantarell", "Lato",
                      ;; "Open Sans", "Iosevka Etoile", "PT Serif".
                      :family "Inter"
                      :weight 'regular
                      :height me-variable-pitch-font-height))

(when (display-graphic-p)
  (me/reset-font-size))

(use-package ligature
  :config
  ;; Enable all ligatures in programming modes
  (ligature-set-ligatures
   'prog-mode
   '( "!!." ">=>" ">>=" ">>>" ">>-" ">->" "->>" "-->" "---" "-<<" "##" "#("
      "#?" "#_" "%%" ".=" ".-" ".." ".?" "+>" "++" "?:" "++" "+++" "..." "+++"
      "/==" "///" "_|_" "www" "&&" "^=" "~~" "~@" "~=" ":::" "::=" "=:=" "==="
      "==>" "=!=" "=>>" "=<<" "=/=" "!==" ":=" ":-" ":+" "<*" "<*>" "*>" "<|"
      "<|>" "|>" "+:" "-:" "=:" "<******>" "<!--" "<==" "<===" "<=" "=>" "=>>"
      "==>" "===>" ">=" "<=>" "<==>" "<===>" "<$" "<=" "<>" "<-" "<<" "<+" "</"
      "#{" "#[" "#:" "#=" "#!"  "<--" "<-<" "<<=" "<<-" "<<<" "<+>" "</>" "###"
      "#_(" "..<" "<====>" "<!---" "<~~" "<~" "~>" "~~>" "::" ":::" "==" "!="
      "===" "!==" "<~~" "<~>" "<*>" "<||" "<|>" "<$>" "<==" "<=>" "<=<" "<->"
      ">=" ">>" ">-" "-~" "-|" "->" "--" "-<" "<~" "<*" "<|" "<:" "?=" "?."
      "??" ";;" "/*" "/=" "/>" "//" "__" "~~" "(*" "*)" "[|" "]#" "::" ":="
      ":>" ":<" "$>" "==" "=>" "!=" "!!" ">:" "\\\\" "://" "<---" "<--" "<<-"
      "<-" "->" "-->" "--->" "<->" "<-->" "<--->" "<---->" "|||>" "<|||" "<==>"
      "<!--" "####" "~~>" "***" "||=" "||>" "~>" "~-" "**" "*>" "*/" "||" "|}"
      "|]" "|=" "|>" "|-" "{|"))
  ;; Enables ligature checks globally in all buffers. You can also do it
  ;; per mode with `ligature-mode'.
  (global-ligature-mode t))

;;; *** Encoding

(let ((my-prefer-coding-system
       '(cp950 gb2312 cp936 gb18030 utf-16 utf-8)))
  (dolist (c my-prefer-coding-system)
    (prefer-coding-system c)))

;;; ** Modeline

(use-package time
  :custom
  ( display-time-24hr-format t)
  ( display-time-default-load-average nil)

  :config
  (display-time))

(use-package simple
  :custom
  ( indent-tabs-mode nil)
  ( blink-matching-paren nil)

  :config
  (column-number-mode)
  (size-indication-mode))

(use-package rfn-eshadow
  :config
  (file-name-shadow-mode))

;; Distinguishes buffers associated with different files of same basename.
(use-package uniquify
  :custom
  ( uniquify-after-kill-buffer-p t)
  ( uniquify-buffer-name-style 'post-forward-angle-brackets)
  ( uniquify-ignore-buffers-re "^\\*")
  ( uniquify-separator "/"))

;;; *** Active window indicator

;; Always draw the glyph so the mode line never reflows; in unselected
;; windows it is painted in the background color, i.e. invisible.
(setq-default mode-line-format
              (cons '(:eval (propertize
                             "⏺ " 'face
                             (if (mode-line-window-selected-p)
                                 (modus-themes-with-colors
                                   (list :foreground red-intense))
                               (list :foreground
                                     (face-attribute 'mode-line-inactive
                                                     :background nil 'default)))))
                    (default-value 'mode-line-format)))

;;; * General editing

(defun me--maybe-enable-auto-revert ()
  "Enable auto-revert-mode for local files only."
  (unless (file-remote-p buffer-file-name)
    (auto-revert-mode 1)))

(use-package autorevert
  :delight auto-revert-mode
  :hook (find-file . me--maybe-enable-auto-revert))

(use-package select
  :custom
  ( select-enable-clipboard t))

(setopt delete-by-moving-to-trash t
        fill-column 80
        history-delete-duplicates t
        standard-indent 2
        tab-always-indent 'complete
        tab-stop-list (number-sequence 2 120 2)
        tab-width 4
        truncate-lines t)

(use-package sort
  :custom
  ( sort-fold-case t))

(use-package comp
  :custom
  ( native-comp-async-report-warnings-errors nil))

(use-package delsel
  :config
  (delete-selection-mode))

(add-hook 'before-save-hook 'time-stamp)

(setopt use-short-answers t)

(put 'narrow-to-region 'disabled nil)
(put 'narrow-to-page   'disabled nil)
(put 'narrow-to-defun  'disabled nil)
(put 'upcase-region    'disabled nil)
(put 'downcase-region  'disabled nil)

(use-package subword
  :config
  (global-subword-mode 1))

(use-package unfill
  :bind ([remap fill-paragraph] . unfill-toggle))

(use-package indent-bars
  :hook (python-base-mode . indent-bars-mode)
  :custom
  ( indent-bars-width-frac 0.2)
  ( indent-bars-no-descend-lists t))

(use-package whitespace
  :delight
  :custom
  ( whitespace-line-column nil)
  ( whitespace-style '( empty face indentation lines-tail
                        space-after-tab space-before-tab
                        tabs trailing))

  :hook (((prog-mode org-mode) . whitespace-mode)
         (before-save . whitespace-cleanup)))

(use-package rainbow-delimiters
  :delight
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package wgrep
  :config (setopt wgrep-auto-save-buffer t))

(use-package golden-ratio-scroll-screen
  :config
  (setopt golden-ratio-scroll-highlight-flag nil)
  (global-set-key [remap scroll-down-command] #'golden-ratio-scroll-screen-down)
  (global-set-key [remap scroll-up-command] #'golden-ratio-scroll-screen-up))

(use-package visual-regexp
  :bind ("M-s q" . vr/query-replace))

;; `jinx' replaces `flyspell': an Enchant-based checker that spell-checks
;; only the visible region and is syntax-aware, so one hook covers prose
;; and code (comments/strings) alike.  Needs libenchant headers to build
;; its module on first load: apt install libenchant-2-dev.  `C-;'
;; (comment-or-uncomment-region) stays global from above; jinx's map is
;; empty by default, so correction goes on `M-$', the traditional
;; `ispell-word' key, alongside `C-M-$' for switching dictionaries.
(use-package jinx
  :delight
  :hook ((prog-mode tex-mode org-mode message-mode) . jinx-mode)
  :bind (:map jinx-mode-map
              ("M-$" . jinx-correct)
              ("C-M-$" . jinx-languages)))

(use-package outline
  :custom
  ( outline-minor-mode-highlight 'append)
  ( outline-minor-mode-use-buttons 'in-margin)

  :config

  (defun lisp-comment-outline-level ()
    (save-excursion
      (save-restriction
        (widen)
        (end-of-line)
        (if (re-search-backward (rx line-start ";;; " (+? "*") " ") nil t)
            (- (- (match-end 0) (match-beginning 0)) 5)
          0))))

  (defun lisp-enable-comment-outline ()
    (setq-local outline-regexp (rx ";;; " (+? "*") " "))
    (setq-local outline-level 'lisp-comment-outline-level)
    (outline-minor-mode))

  (add-hook 'emacs-lisp-mode-hook #'lisp-enable-comment-outline))

;; When enabled, it provides a pop-up window displaying available key bindings
;; and their associated commands after you type an incomplete prefix key.
(use-package which-key
  :delight
  :config (which-key-mode))

(use-package separedit
  :bind ("C-c ," . separedit)
  :custom
  ( separedit-continue-fill-column t)
  ( separedit-default-mode 'markdown-mode))

;; Workaround for tramp.
;;
;; tramp-loaddefs.el is modified after straight builds the tramp directory.
;; This results in dirty directory and prevents straight from pulling.
(call-process-shell-command
 "cd ~/.cache/emacs/straight/repos/tramp && git restore tramp-loaddefs.el")

(use-package tramp
  :custom
  ( tramp-use-connection-share nil)
  ( tramp-use-scp-direct-remote-copying t)
  ( tramp-verbose 1)
  :config
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path))

;; Workaround for tramp.
;;
;; tramp-loaddefs.el is modified after straight builds the tramp directory.
;; This results in dirty directory and prevents straight from pulling.
(call-process-shell-command
 "cd ~/.cache/emacs/straight/repos/tramp && git restore tramp-loaddefs.el")

(use-package ssh-config-mode
  :mode (("/\\.ssh/config\\'"     . ssh-config-mode)
         ("/sshd?_config\\'"      . ssh-config-mode)
         ("/known_hosts\\'"       . ssh-known-hosts-mode)
         ("/authorized_keys2?\\'" . ssh-authorized-keys-mode)))

(use-package term
  :custom
  ( term-prompt-regexp "^[^#$%>\\n]*[#$%>] *"))

(use-package vterm
  :custom
  ;; The vterm shell-side prompt confuses tramp.
  ( vterm-use-vterm-prompt-detection-method nil))

;;; ** Undo
;;
;; Vundo supports navigating undo as a tree structure, and works well with
;; undo/redo history loaded by undo-fu-session, although there are no
;; inter-dependencies as both packages operate on Emacs built-in undo.

;; Saves the undo history across sessions.
(use-package undo-fu-session
  :custom
  ( undo-fu-session-directory (file-name-as-directory
                               (file-name-concat me-emacs-cache-dir "undo")))
  :config
  (undo-fu-session-global-mode))

;; Navigates undo history in a tree style.
(use-package vundo
  :bind (("C-x u" . vundo)
         :map vundo-mode-map
         ("l"       . #'vundo-forward)
         ("<right>" . #'vundo-forward)
         ("h"       . #'vundo-backward)
         ("<left>"  . #'vundo-backward)
         ("j"       . #'vundo-next)
         ("<down>"  . #'vundo-next)
         ("k"       . #'vundo-previous)
         ("<up>"    . #'vundo-previous)
         ("<home>"  . #'vundo-stem-root)
         ("<end>"   . #'vundo-stem-end)
         ("q"       . #'vundo-quit)
         ("C-g"     . #'vundo-quit)
         ("RET"     . #'vundo-confirm)))

;;; ** Searching

;; Show the search result count.
(use-package anzu
  :delight
  :custom
  ( anzu-search-threshold 1000)

  :config
  (global-anzu-mode)
  (global-set-key [remap query-replace] #'anzu-query-replace)
  (global-set-key [remap query-replace-regexp] #'anzu-query-replace-regexp)

  (defvar me--anzu-pdf-cache nil
    "Cache (QUERY . MATCHES) for PDF anzu searches.")

  (defun me/anzu--update-pdf (orig-fn query)
    "Advice for `anzu--update' to support `pdf-view-mode'.
Search the PDF document via pdf-info and update anzu's match count."
    (if (not (derived-mode-p 'pdf-view-mode))
        (funcall orig-fn query)
      (when (>= (length query) anzu-minimum-input-length)
        (let* ((case-fold-search isearch-case-fold-search)
               (all-matches (if (and me--anzu-pdf-cache
                                     (anzu--use-result-cache-p query))
                                (cdr me--anzu-pdf-cache)
                              (let ((result (if isearch-regexp
                                                (pdf-info-search-regexp query)
                                              (pdf-info-search-string query))))
                                (setq me--anzu-pdf-cache (cons query result))
                                result)))
               (total (length all-matches))
               (cur-page (or pdf-isearch-current-page (pdf-view-current-page)))
               (cur-match pdf-isearch-current-match)
               (curpos 0))
          (when cur-match
            (let ((before-count 0)
                  (page-idx 0))
              (dolist (m all-matches)
                (let ((page (alist-get 'page m)))
                  (cond
                   ((< page cur-page) (cl-incf before-count))
                   ((= page cur-page) (cl-incf page-idx)
                    (when (and (zerop curpos)
                               (equal cur-match
                                      (pdf-util-scale-relative-to-pixel
                                       (alist-get 'edges m) 'round)))
                      (setq curpos (+ before-count page-idx)))))))
              (when (zerop curpos)
                (setq curpos (+ before-count 1)))))
          (setq anzu--total-matched total
                anzu--overflow-p nil
                anzu--current-position curpos
                anzu--last-search-state (cons (anzu--isearch-regexp-function)
                                              isearch-regexp)
                anzu--last-isearch-string query)
          (force-mode-line-update)))))
  (advice-add 'anzu--update :around #'me/anzu--update-pdf))

(use-package imenu-list
  :config
  (setopt imenu-list-position 'left))

(use-package imenu
  :custom
  ( imenu-sort-function #'imenu--sort-by-name))

;;; ** Completion

(use-package abbrev
  :custom
  ( abbrev-file-name (file-name-concat me-emacs-data-dir "abbrev_defs")))

;; Corfu - in-buffer completion popup, the capf-native counterpart to the
;; Vertico stack.  `corfu-auto' nil keeps it on-demand: `tab-always-indent'
;; is set to `complete' above, so TAB indents first and completes at point
;; once indentation is satisfied (the old `company-indent-or-complete-common'
;; behaviour).
(use-package corfu
  :custom
  ( corfu-cycle t)
  ( corfu-auto nil)
  :init
  (global-corfu-mode))

;; Kind icons in the margin, matching `company-text-icons-margin'.  Reuses
;; the `nerd-icons' font already loaded for dirvish/ibuffer.
(use-package nerd-icons-corfu
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

;;; * Bookkeeping

(defun me--force-backup-of-buffer ()
  "Force to backup buffer."
  (setq-local buffer-backed-up nil))

(defun me--cleanup-old-files (directory nday)
  "Cleanup DIRECTORY files older than NDAY."
  (let ((age (* 60 60 24 (or nday 7)))
        (current (float-time)))
    (message "Deleting old backup files...")
    (dolist (file (directory-files directory t))
      (when (and (backup-file-name-p file)
                 (> (- current (float-time (nth 5 (file-attributes file))))
                    age))
        (message "delete: %s" file)
        (if (file-directory-p file)
            (delete-directory file t)
          (delete-file file))))))

(use-package files
  :custom
  ( backup-by-copying t)
  ( confirm-kill-emacs 'yes-or-no-p)
  ( delete-old-versions t)
  ( kept-new-versions 30)
  ( kept-old-versions 30)
  ( small-temporary-file-directory "/tmp/")
  ( version-control t)
  ( view-read-only t)

  :config
  (let ((backup-dir (file-name-as-directory
                     (file-name-concat me-emacs-cache-dir "backup"))))
    (unless (file-exists-p backup-dir)
      (mkdir backup-dir t))
    (setopt backup-directory-alist `(("." . ,backup-dir)))
    (me--cleanup-old-files backup-dir 7))

  ;; Backup buffer before each save.
  (add-hook 'before-save-hook #'me--force-backup-of-buffer))

(defun me--make-temp-file-in-tmp (args)
  "Make temporary file in /tmp instead of PREFIX and pass ARGS along."
  (cons
   (file-name-as-directory
    (concat (file-remote-p (car args)) temporary-file-directory))
   (cdr args)))
(advice-add 'make-temp-file :filter-args #'me--make-temp-file-in-tmp)

(defun me--make-file-precious-when-remote ()
  "Set FILE-PRECIOUS-FLAG for remote files."
  (when (file-remote-p default-directory)
    (setq-local file-precious-flag t)))
(add-hook 'find-file-hook #'me--make-file-precious-when-remote)

(setopt auto-save-list-file-prefix
        (file-name-concat me-emacs-cache-dir "auto-save-list/saves-"))

;; Save recent visited file list.
(use-package recentf
  :custom
  ( recentf-max-saved-items 50)
  ( recentf-save-file (file-name-concat me-emacs-cache-dir "recentf"))

  :config
  (let ((ignores `(,(file-name-concat me-emacs-cache-dir ".*") "~/.mail/.*")))
    (mapc (lambda (x) (add-to-list 'recentf-exclude x)) ignores))

  (recentf-mode))

;; Save minibuffer history
(use-package savehist
  :custom
  ( savehist-additional-variables '(search-ring regexp-search-ring))
  ( savehist-file (file-name-concat me-emacs-cache-dir "savehist"))

  :config
  (savehist-mode))

;; Save file editing positions across sessions.
(use-package saveplace
  :custom
  ( save-place-file (file-name-concat me-emacs-cache-dir "saveplace"))
  :config (save-place-mode))

;; Save *scratch* buffer content to files.
(use-package persistent-scratch
  :custom
  ( persistent-scratch-backup-directory
    (file-name-as-directory (file-name-concat me-emacs-cache-dir "scratch.d")))
  ( persistent-scratch-save-file
    (file-name-concat me-emacs-cache-dir "scratch.d/scratch"))

  :config
  (unless (file-exists-p persistent-scratch-backup-directory)
    (mkdir persistent-scratch-backup-directory t))

  (setopt persistent-scratch-backup-filter
           (persistent-scratch-keep-backups-not-older-than (days-to-time 30)))
  (persistent-scratch-setup-default))

(use-package bookmark
  :custom
  ( bookmark-default-file (file-name-concat me-emacs-data-dir "bookmarks"))
  :config
  (defun me--init-bookmark-bmenu ()
    (setq-local writeroom-width 150)
    (set-face-bold 'bookmark-menu-bookmark nil)
    (hl-line-mode))

  (add-hook 'bookmark-bmenu-mode-hook #'me--init-bookmark-bmenu))

;;; * Project

(use-package project
  :custom
  ;; Treat any directory containing a `.project' file as a project root, so
  ;; non-VC directories can be remembered via `project-remember-projects-under'.
  ( project-vc-extra-root-markers '(".project")))

;;; * Dired

(use-package dired
  :custom
  ( dired-dwim-target t)
  ( dired-recursive-deletes 'always)
  ( dired-recursive-copies 'always)
  ( dired-listing-switches
   "-l --almost-all --human-readable --group-directories-first --no-group")

  :config
  ;; This command is useful when you want to close the window of `dirvish-side'
  ;; automatically when opening a file
  (put 'dired-find-alternate-file 'disabled nil)

  (defun me--dired-copy-filename-advice (filename)
    "Advice for `dired-copy-filename-as-kill' to provide format options.
FILENAME is the return value from `dired-copy-filename-as-kill'."
    (when filename
      (let* ((full-path (dired-get-filename nil t))
             (basename (file-name-nondirectory full-path))
             (absolute (or (file-remote-p full-path 'localname)
                          (expand-file-name full-path)))
             (with-host full-path)
             (candidates `((,basename . ,basename)
                          (,absolute . ,absolute)
                          (,with-host . ,with-host)))
             (choice (completing-read "Copy filename as: "
                                     (mapcar #'car candidates)
                                     nil t))
             (selected (alist-get choice candidates nil nil #'string=)))
        (when selected
          (kill-new selected)
          (message "Copied: %s" selected))
        selected)))

  (advice-add 'dired-copy-filename-as-kill
              :filter-return #'me--dired-copy-filename-advice))

(use-package async
  :delight dired-async-mode
  :config (dired-async-mode))

(use-package nerd-icons)

(use-package dirvish
  :init (dirvish-override-dired-mode)

  :custom
  ( dirvish-quick-access-entries ; It's a custom option, `setq' won't work
   '(("h" "~/"                               "Home")
     ("d" "~/Downloads/"                     "Downloads")
     ("e" "~/.local/share/emacs"             "Emacs data")
     ("sm" "/ssh:makermaker-workstation:~/"  "SSH server")
     ("t" "~/.local/share/Trash/"            "TrashCan")))

  :config
  ;; (dirvish-peek-mode)             ; Preview files in minibuffer
  ;; (dirvish-side-follow-mode)      ; similar to `treemacs-follow-mode'
  (setq dirvish-mode-line-format
        '(:left (sort symlink) :right (omit yank index)))
  (setq dirvish-attributes           ; The order *MATTERS* for some attributes
        '( vc-state subtree-state nerd-icons collapse git-msg file-time
           file-size)
        dirvish-side-attributes
        '( vc-state nerd-icons collapse file-size))
  ;; Open large directory (over 1000 files) asynchronously with `fd' command
  (setq dirvish-large-directory-threshold 1000)

  ;; Single-pane dired by default (no parent, no preview).  Pop the
  ;; full-frame layout (parent | current | preview) on demand with
  ;; `dirvish-layout-toggle' (also under the setup menu: `a' then `f').
  (setq dirvish-default-layout nil)

  :bind ; Bind `dirvish-fd|dirvish-side|dirvish-dwim' as you see fit
  (("C-c f" . dirvish)
   :map dirvish-mode-map               ; Dirvish inherits `dired-mode-map'
   (";"   . dired-up-directory)        ; So you can adjust `dired' bindings here
   ("?"   . dirvish-dispatch)          ; [?] a helpful cheatsheet
   ("a"   . dirvish-setup-menu)        ; [a]ttributes settings:`t' toggles mtime, `f' toggles fullframe, etc.
   ("f"   . dirvish-file-info-menu)    ; [f]ile info
   ("o"   . dirvish-quick-access)      ; [o]pen `dirvish-quick-access-entries'
   ("s"   . dirvish-quicksort)         ; [s]ort flie list
   ("r"   . dirvish-history-jump)      ; [r]ecent visited
   ("l"   . dirvish-ls-switches-menu)  ; [l]s command flags
   ("v"   . dirvish-vc-menu)           ; [v]ersion control commands
   ("*"   . dirvish-mark-menu)
   ("y"   . dirvish-yank-menu)
   ("N"   . dirvish-narrow)
   ("^"   . dirvish-history-last)
   ("TAB" . dirvish-subtree-toggle)
   ("M-f" . dirvish-history-go-forward)
   ("M-b" . dirvish-history-go-backward)
   ("M-e" . dirvish-emerge-menu)))

;;; * Calendar

(use-package solar
  :custom
  ;; Montreal
  ( calendar-latitude [45 50 north])
  ( calendar-longitude [73 57 west])
  ;; London
  ;; ( calendar-latitude [51 50 north])
  ;; ( calendar-longitude [0 12 west])
  )

(use-package calendar
  :custom
  ( calendar-chinese-all-holidays-flag t)
  ( calendar-intermonth-header
    (propertize "Wk" 'font-lock-face 'shadow))
  ( calendar-intermonth-text
    '(propertize
      (format "%2d"
              (car (calendar-iso-from-absolute
                    (calendar-absolute-from-gregorian
                     (list month day year)))))
      'font-lock-face 'shadow))
  ( calendar-mark-diary-entries-flag t)
  ( calendar-mark-holidays-flag t)
  ( calendar-view-diary-initially-flag nil)
  ( calendar-view-holidays-initially-flag nil)
  ( calendar-week-start-day 1)
  ( diary-file (file-name-concat me-emacs-data-dir "time-machine/diary"))

  :config
  (calendar-set-date-style 'iso))

(use-package cal-china-x
  :config
  (setq cal-china-x-important-holidays cal-china-x-chinese-holidays)

  (setopt holiday-other-holidays
          (append '((holiday-fixed 3  8  "婦女節")
                    (holiday-fixed 3  12 "植樹節")
                    (holiday-fixed 5  4  "青年節")
                    (holiday-fixed 6  1  "兒童節")
                    (holiday-fixed 9  10 "教師節")
                    ;; 阴历节日
                    (holiday-lunar 1 15  "元宵節 (上元節)")
                    (holiday-lunar 2 2   "中和節 (青龍節，龍抬頭)")
                    (holiday-lunar 3 3   "上巳節 (黄帝诞辰)")
                    (holiday-lunar 7 7   "七夕節 (乞巧節)")
                    (holiday-lunar 7 15  "中元節 (鬼節)")
                    (holiday-lunar 9 9   "重陽節"))
                  holiday-other-holidays))

  (setopt calendar-holidays
          (append cal-china-x-chinese-holidays
                  cal-china-x-general-holidays
                  holiday-other-holidays))

  ;; Prevents cal-china-x from chaning the date format in diary.
  (setopt calendar-date-display-form calendar-iso-date-display-form))

;;; * Buffer management

(use-package ibuffer
  :custom
  ( ibuffer-show-empty-filter-groups nil)
  :config
  (setq ibuffer-formats
        '(( mark modified read-only " "
            (name 30 30 :left :elide) " "
            (size-h 9 -1 :right) " "
            (mode 24 24 :left :elide) " "
            filename-and-process))))

(defun me--init-ibuffer ()
  "Initialize ibuffer mode."
  (ibuffer-auto-mode 1)
  (ibuffer-switch-to-saved-filter-groups "default")
  (local-set-key (kbd "<right>") 'ibuffer-forward-filter-group)
  (local-set-key (kbd "<left>") 'ibuffer-backward-filter-group)
  (hl-line-mode 1))

(use-package ibuf-ext
  :config
  (setq ibuffer-saved-filter-groups
        `(("default"
           ("Planner"
            (or (mode . org-agenda-mode)
                (name . "\\.bbdb")
                (mode . bbdb-mode)
                (name . "^\\*Calendar\\*$")
                (name . "^diary$")
                (filename . "emacs/notes/.*")
                (name . "time-machine.txt")
                (filename . "Dropbox/plan.*")))
           ("Dired"
            (or (mode . dired-mode)
                (mode . dirvish-mode)))
           ("Web"
            (or (name . "\\.js")
                (name . "\\.s?css")
                (name . "\\.html")
                (name . "\\.php")
                (name . "\\.xml")
                (mode . yaml-mode)))
           ("PDF"
            (or (mode . pdf-view-mode)))
           ("Bibliography"
            (or (filename . "bibliography")))
           ("Text"
            (or (name . "\\.\\(tex\\|bib\\|csv\\)")
                (mode . org-mode)
                (name . "\\.md")
                (mode . text-mode)))
           ("Emacs Config"
            (or (mode . emacs-lisp-mode)))
           ("Coding"
            (or (mode . shell-script-mode)
                (mode . sh-mode)
                (name . "\\.[ch]\\(pp\\|xx\\|\\+\\+\\)?")
                (mode . python-mode)
                (mode . python-ts-mode)
                (name . "\\.ya?ml")
                (name . "\\.R")
                (name . "\\.lua")))
           ("Mail"
            (or (mode . message-mode)
                (mode . notmuch-hello-mode)))
           ("Console"
            (or (mode . inferior-ess-mode)
                (mode . inferior-python-mode)
                (mode . gnuplot-comint-mode)
                (mode . vterm-mode)
                (mode . eat-mode)))
           ("Helper"
            (or (mode . makefile-mode)
                (mode . makefile-gmake-mode)
                (mode . cmake-mode)
                (mode . calc-mode)
                (mode . Info-mode)
                (mode . help-mode)
                (mode . ess-help-mode)
                (name . "^\\*scratch\\*$")))
           ("Image"
            (or (mode . image-mode))))))

  :hook (ibuffer-mode . me--init-ibuffer)

  :config
  (define-ibuffer-column size-h
    (:name "Size" :inline t)
    (cond ((> (buffer-size) 1000000)
           (format "%7.1fM" (/ (buffer-size) 1000000.0)))
          ((> (buffer-size) 1000)
           (format "%7.1fk" (/ (buffer-size) 1000.0)))
          (t (format "%8dB" (buffer-size))))))

;;; * Miscellaneous

(use-package eldoc
  :delight)

;;; ** Web

(use-package web-mode
  :mode ("\\.\\(html\\|htm\\)\\'" "\\.php\\'")
  :custom
  ( web-mode-code-indent-offset 2)
  ( web-mode-css-indent-offset 2)
  ( web-mode-enable-current-element-highlight t)
  ( web-mode-markup-indent-offset 2))

(use-package js
  :custom (js-indent-level 2))

(use-package jsonnet-mode)

;;; ** C

(use-package google-c-style
  :hook (c-mode-common . google-set-c-style))

(use-package cc-mode
  :bind (:map c++-mode-map
              ("C-!" . clang-format))
  :mode "\\.h\\'")

(use-package clang-format)

;;; ** Python

(use-package python-isort)

(defun me--isort-region-or-buffer (beg end)
  "Sort region in BEG and END if active, whole buffer otherwise."
  (interactive (if (use-region-p)
                   (list (region-beginning) (region-end))
                 (list nil nil)))
  (if (region-active-p)
      (progn
        (python-isort-region beg end)
        (deactivate-mark)
        (message "Region sorted."))
    (python-isort-buffer)
    (message "All imports sorted.")))

(use-package blacken
  :custom
  ( blacken-executable "~/.venv/bin/pyink"))

(use-package flycheck
  ;; Load once Eglot does.  flycheck 40+ ships native Eglot support, so no
  ;; third-party bridge is needed: `global-flycheck-eglot-mode' feeds the
  ;; server's diagnostics into flycheck and -- via `flycheck-eglot-exclusive'
  ;; (on by default) -- turns off Eglot's flymake backend.
  :after eglot
  :config
  (global-flycheck-eglot-mode 1))

(use-package eglot
  :defer t
  ;; Don't auto-start: over TRAMP the server handshake is slow enough to be a
  ;; drag on every remote Python buffer.  Start it on demand with `M-x eglot'
  ;; (or `M-x eglot-ensure') when LSP features are actually wanted.
  :custom
  ;; Connect asynchronously so opening a (remote) file never blocks Emacs while
  ;; the server starts.  Over TRAMP the ssh + server spin-up costs a few
  ;; seconds; LSP features light up once the handshake finishes.
  ( eglot-sync-connect nil)
  ;; Remote server startup over ssh is slow -- give it room before giving up.
  ( eglot-connect-timeout 120)
  ;; The JSON-RPC events buffer logs every message, a real drag over TRAMP.
  ;; Disable it (this replaces the old `eglot-events-buffer-size').
  ( eglot-events-buffer-config '(:size 0 :format short))
  ;; Don't nag with server progress reports in the echo area.
  ( eglot-report-progress nil)
  ;; Drop the server when its last managed buffer is killed.
  ( eglot-autoshutdown t)
  :config
  ;; Let LSP responses arrive in bigger chunks -- helps throughput generally,
  ;; and especially over a TRAMP pipe.
  (setq read-process-output-max (* 1024 1024)))

(use-package python
  :init
  ;; Pin the grammar: python.el's font-lock/docstring queries expect this
  ;; grammar's node shapes (e.g. docstrings wrapped in `expression_statement').
  ;; Reinstall with `M-x treesit-install-language-grammar'.
  (add-to-list 'treesit-language-source-alist
               '(python "https://github.com/tree-sitter/tree-sitter-python" "v0.23.6"))

  ;; Tree-sitter pilot: open Python via `python-ts-mode' when the grammar
  ;; is present.  `python-base-mode' is the shared parent of `python-mode'
  ;; and `python-ts-mode', so the hook and keymap below reach both.
  (when (and (fboundp 'treesit-language-available-p)
             (treesit-language-available-p 'python))
    (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode)))

  (defun me--init-python()
    "Init python model."
    (setq-local comment-inline-offset 2)
    (setq-local yas-indent-line 'fixed)
    (setq-local comment-column 0)
    (eldoc-mode -1))
  :hook (python-base-mode . me--init-python)
  :mode ("\\.py\\'" . python-mode)
  ;; python.el binds C-c C-s directly in `python-mode-map', and
  ;; `python-ts-mode-map' is a copy that inherits it -- a parent
  ;; (`python-base-mode-map') binding would be shadowed, so bind in both
  ;; concrete maps.
  :bind (:map python-mode-map
              ("C-!" . #'blacken-buffer)
              ("C-c C-s" . #'me--isort-region-or-buffer)
              :map python-ts-mode-map
              ("C-!" . #'blacken-buffer)
              ("C-c C-s" . #'me--isort-region-or-buffer))
  :custom
  ( python-indent-offset 2))

(use-package json-mode)
(use-package yaml-mode)
(use-package cython-mode)
(use-package protobuf-mode)

;;; ** Image

(use-package image-mode
  :bind (:map image-mode-map
              ("H"   . image-transform-fit-to-window)
              ("q"   . quit-window)
              ("Q"   . kill-current-buffer)
              ("r"   . image-transform-set-rotation)
              ("W"   . image-transform-fit-to-window)
              ("SPC" . image-transform-reset-to-initial)))

;;; ** Octave

(use-package octave
  :mode "\\.m\\'"
  :custom ( octave-comment-char ?%))

;;; ** Markdown

(defun me--init-markdown ()
  "Initialize markdown mode."
  (turn-on-auto-fill)

  (setq-local ispell-skip-region-alist
              (append '(("`" "`") ("^```" . "^```"))
                      ispell-skip-region-alist)))

;; markdown-mode already gives `markdown-code-face' a fixed-pitch
;; inheritance, and inline-code/pre/table faces chain off it.  Only the
;; fence-info, checkbox and math faces need pinning so nothing in a code
;; context turns proportional under `variable-pitch-mode'.  Mirrors
;; `me--org-apply-fixed-pitch' in org-conf.el.
(defconst me--markdown-fixed-pitch-faces
  '(markdown-code-face markdown-language-keyword-face
    markdown-language-info-face markdown-gfm-checkbox-face
    markdown-math-face)
  "Markdown faces kept fixed-pitch under `variable-pitch-mode'.")

(defun me--markdown-apply-fixed-pitch (&rest _)
  "Make `me--markdown-fixed-pitch-faces' inherit `fixed-pitch'.
`fixed-pitch' is appended to each face's existing inheritance so the
face's own colours survive.  Run on `enable-theme-functions' as well as
at load, since a theme switch resets inheritance to the face default."
  (dolist (face me--markdown-fixed-pitch-faces)
    (when (facep face)
      (let* ((cur (face-attribute face :inherit nil))
             (lst (cond ((eq cur 'unspecified) nil)
                        ((listp cur) cur)
                        (t (list cur)))))
        (unless (memq 'fixed-pitch lst)
          (set-face-attribute face nil
                              :inherit (append lst '(fixed-pitch))))))))

(with-eval-after-load 'markdown-mode (me--markdown-apply-fixed-pitch))
(add-hook 'enable-theme-functions #'me--markdown-apply-fixed-pitch)

(defun me--markdown-local-preview-file (orig &rest args)
  "Keep markdown preview output local when the source is on TRAMP.
`markdown-export-file-name' derives its output path from the buffer's
file name, which for a remote buffer would write the HTML back onto the
remote host.  Redirect such output to a local temp file instead."
  (let ((name (apply orig args)))
    (if (and name (file-remote-p name))
        (expand-file-name (concat (md5 name) ".html")
                          temporary-file-directory)
      name)))

(use-package markdown-mode
  :custom
  (markdown-hide-urls t)
  :hook (markdown-mode . me--init-markdown)
  :config
  (advice-add 'markdown-export-file-name :around #'me--markdown-local-preview-file))

;;; * Vertico (completion framework)

;; Vertico - vertical completion UI
(use-package vertico
  :custom
  ( vertico-cycle t)
  ( vertico-resize nil)
  ( vertico-count 15)

  :config
  (vertico-mode)

  ;; Load vertico-directory extension for better file navigation
  (require 'vertico-directory)
  (keymap-set vertico-map "RET"   #'vertico-directory-enter)
  (keymap-set vertico-map "DEL"   #'vertico-directory-delete-char)
  (keymap-set vertico-map "M-DEL" #'vertico-directory-delete-word)
  (add-hook 'rfn-eshadow-update-overlay-hook #'vertico-directory-tidy))

;; Orderless - flexible completion matching
(use-package orderless
  :custom
  ( completion-styles '(orderless basic))
  ( completion-category-defaults nil)
  ( completion-category-overrides '((file (styles basic partial-completion)))))

;; Marginalia - rich annotations in minibuffer
(use-package marginalia
  :config
  (marginalia-mode))

;; Consult - enhanced search and navigation commands
(use-package consult
  :bind (;; Custom bindings
         ("C-b"     . consult-buffer)
         ("M-s o"   . consult-line)       ; was helm-occur
         ("M-s s"   . consult-line)       ; was helm-swoop
         ("M-s g"   . consult-ripgrep)    ; was helm-ag
         ("M-s a"   . consult-ripgrep)    ; was helm-ag
         ("M-s l"   . consult-line-multi) ; multi-buffer search
         ("C-c h d" . consult-bookmark)   ; was helm-bookmarks

         ;; Additional useful bindings
         ("C-c h r" . consult-recent-file)
         ("C-c h m" . consult-mark)
         ("C-c h o" . consult-outline)
         ("C-c h i" . consult-imenu))

  :custom
  ( consult-narrow-key "<")
  ( consult-preview-key "M-.")

  :config
  ;; Configure preview behavior
  (consult-customize
   consult-ripgrep consult-grep consult-git-grep
   :preview-key '(:debounce 0.4 any))

  (consult-customize
   consult-theme
   :preview-key '(:debounce 0.5 any)))

;; Embark - context actions on minibuffer candidates
(use-package embark
  :bind (("C-."   . embark-act)
         ("C-h B" . embark-bindings))   ; show bindings for current prefix

  :init
  (setq prefix-help-command #'embark-prefix-help-command)

  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package embark-consult
  :after (embark consult)
  :hook (embark-collect-mode . consult-preview-at-point-mode))

(use-package re-builder
  :custom
  (reb-re-syntax 'string))

(use-package dockerfile-mode)

;;; * Note taking

;;; ** Org roam
;; This is the note taking infra or backend.

(use-package org-roam
  :custom
  ( org-roam-directory (file-name-concat me-emacs-data-dir "notes"))
  ;; Skip the archived `old/' folder when scanning/syncing the roam db.
  ( org-roam-file-exclude-regexp '("/old/"))
  ( org-roam-complete-everywhere t)
  ( org-roam-graph-viewer nil)
  ( org-roam-capture-templates
    '(("d" "default" plain "%?"
      :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                         "#+title: ${title}\n")
      :unnarrowed t)
     ("m" "maker" plain "%?"
      :target (file+head "makermaker/%<%Y%m%d%H%M%S>-${slug}.org"
                         "#+title: ${title}\n#+filetags: maker2\n")
      :unnarrowed t)))
  :bind ( :prefix-map me-org-roam-command-map
          :prefix "C-c n"
          ("c" . org-roam-capture)
          ("f" . org-roam-node-find)
          ("g" . org-roam-graph)
          ("i" . org-roam-node-insert)
          ("l" . org-roam-buffer-toggle)
          :map org-mode-map
          ("C-M-i" . completion-at-point))
  :config
  (org-roam-db-autosync-mode))

;; ** Bibliography and PDF reading
;; Extracted to lisp/bib-conf.el to keep init.el manageable.
(use-package bib-conf
  :straight nil
  :load-path "~/.config/emacs/lisp")

;;; * Mail

(use-package mail-conf
  :straight nil
  :load-path "~/.config/emacs/lisp")

;;; ** Contacts

(use-package bbdb
  ;; Upstream on git.savannah.nongnu.org is flaky (intermittent fetch
  ;; failures via its HTTPS redirect). Use the GitHub mirror instead.
  :straight (bbdb :type git :host github :repo "emacsmirror/bbdb")
  :custom
  ( bbdb-allow-duplicates t)
  ( bbdb-complete-mail-allow-cycling t)
  ( bbdb-file (file-name-concat me-emacs-data-dir "contacts.bbdb.gz"))
  ( bbdb-mail-user-agent 'message-user-agent)
  ( bbdb-message-all-addresses t)
  ( bbdb-mua-pop-up nil)

  :config
  (bbdb-initialize 'message 'anniv)
  (add-hook 'message-setup-hook 'bbdb-mail-aliases))

;;; * Theme

(use-package modus-themes
  :custom
  ( modus-themes-italic-constructs nil)

  :config
  (require-theme 'modus-themes)
  ;; Render docstrings in the comment color.  `python-ts-mode' (and
  ;; others) tag docstrings with `font-lock-doc-face', which modus maps to
  ;; the `docstring' palette key; point it at the `comment' mapping (ahead
  ;; of the faint preset, first match wins) so the two always match.
  (setq modus-themes-common-palette-overrides
        (cons '(docstring comment)
              modus-themes-preset-overrides-faint))
  ;; Leave `modus-themes-to-rotate' at its default (nil = all themes) so the
  ;; interactive `modus-themes-rotate-dark' / `-light' cycle through every
  ;; dark / light variant.  `me-sync-theme-to-system' below still lands on the
  ;; plain variant: it only rotates when crossing modes, so the current theme
  ;; is never in the filtered list and the rotation falls to element 0 --
  ;; `modus-vivendi' / `modus-operandi', the first in `modus-themes-items'.
  (load-theme 'modus-operandi :no-confirm))

;;; ** Face Customizations

;; `enable-theme' recalculates every face the theme specifies, which
;; silently discards a bare `set-face-attribute' done once at startup.
;; Switching modus-operandi to modus-vivendi used to revert all of these.
;; Reapplying from `enable-theme-functions' fixes that, and as a side
;; effect makes the whole block order-independent: it no longer has to
;; sit after `load-theme'.

(defconst me--face-tweak-features
  '(vundo cal-china-x notmuch-tag consult marginalia agent-shell-markdown)
  "Features defining faces that `me--apply-face-tweaks' overrides.
Reapplied on each one's load, since a package can load either before or
after a theme change.  These are the features that define the faces, not
necessarily the ones I configure: `notmuch-tag-deleted' lives in
notmuch-tag.el, which notmuch-tree and notmuch-show pull in without
notmuch.el.")

(defun me--apply-face-tweaks (&rest _)
  "Reapply my face overrides on top of whatever theme is now active.
On `enable-theme-functions', so this runs on every `load-theme'.
Faces from lazy packages are guarded because `set-face-attribute'
errors on a face that does not exist yet, which would abort the rest of
this function.  The guard is `facep' rather than `featurep': existing is
the actual precondition, and it stays right regardless of which file
ends up defining the face."
  ;; Mirror the default mono face so code/tables under
  ;; `variable-pitch-mode' match the surrounding prose in size.
  (set-face-attribute 'fixed-pitch nil
                      :family "Maple Mono NF CN" :weight 'light
                      :height me-default-font-height)
  (set-face-attribute 'bold nil :weight 'semi-bold)
  (set-face-attribute 'region nil :extend nil)
  (dolist (face '(mode-line mode-line-active mode-line-inactive))
    (set-face-attribute face nil :family "Iosevka SS09"))
  (when (facep 'vundo-highlight)
    (set-face-attribute 'vundo-highlight nil :inverse-video t))
  (when (facep 'cal-china-x-important-holiday-face)
    (modus-themes-with-colors
      (set-face-attribute 'cal-china-x-important-holiday-face nil
                          :background bg-red-intense)))
  (when (facep 'notmuch-tag-deleted)
    (set-face-attribute 'notmuch-tag-deleted nil
                        :inherit 'modus-themes-mark-del))
  (when (facep 'consult-file)
    (modus-themes-with-colors
      (set-face-attribute 'consult-file nil
                          :inherit 'unspecified
                          :foreground fg-dim
                          :slant 'normal)))
  (when (facep 'marginalia-documentation)
    (set-face-attribute 'marginalia-documentation nil
                        :weight 'light
                        :slant 'normal))
  (when (facep 'agent-shell-markdown-table-zebra)
    (modus-themes-with-colors
      (set-face-attribute 'agent-shell-markdown-table-zebra nil
                          :inherit 'agent-shell-markdown-table
                          :background bg-dim))))

(add-hook 'enable-theme-functions #'me--apply-face-tweaks)

(dolist (feature me--face-tweak-features)
  (with-eval-after-load feature
    (me--apply-face-tweaks)))

;; The theme above loaded before the hook existed, so seed it once.
(me--apply-face-tweaks)

;;; ** System dark/light sync

;; Follow the desktop's color-scheme preference, read from the freedesktop
;; portal over D-Bus.  Portal-based so it works under any desktop and needs
;; no polling (this is the native-Wayland pgtk build; no X selections).
;; The portal's color-scheme is 0 = no preference, 1 = prefer dark,
;; 2 = prefer light.

(require 'dbus)

(defun me--system-color-scheme ()
  "Return `dark' or `light' from the freedesktop desktop portal.
Fall back to `light' when the portal is unreachable or states no
preference (color-scheme 0).  `Read' returns a variant wrapping a
variant, hence the `caar'."
  (pcase (ignore-errors
           (caar (dbus-call-method
                  :session "org.freedesktop.portal.Desktop"
                  "/org/freedesktop/portal/desktop"
                  "org.freedesktop.portal.Settings" "Read"
                  "org.freedesktop.appearance" "color-scheme")))
    (1 'dark)
    (_ 'light)))

(defun me--current-background-mode ()
  "Return `dark' or `light' for the modus theme now loaded, or nil."
  (when-let* ((theme (modus-themes-get-current-theme)))
    (if (memq theme (modus-themes-filter-by-background-mode
                     modus-themes-items 'dark))
        'dark 'light)))

(defun me-sync-theme-to-system (&optional scheme)
  "Load a modus theme whose background mode matches the system SCHEME.
SCHEME defaults to the current value from `me--system-color-scheme'.
Only switches when the loaded theme is of the wrong mode, so repeated
calls -- and the portal signal firing for unrelated settings -- do not
needlessly churn the theme."
  (interactive)
  (let ((scheme (or scheme (me--system-color-scheme))))
    (unless (eq scheme (me--current-background-mode))
      (pcase scheme
        ('dark (modus-themes-rotate-dark))
        ('light (modus-themes-rotate-light))))))

;; React to the user toggling their system theme while Emacs runs.
(dbus-register-signal
 :session "org.freedesktop.portal.Desktop"
 "/org/freedesktop/portal/desktop"
 "org.freedesktop.portal.Settings" "SettingChanged"
 (lambda (namespace key value)
   (when (and (string= namespace "org.freedesktop.appearance")
              (string= key "color-scheme"))
     (me-sync-theme-to-system
      (pcase (if (consp value) (car value) value)
        (1 'dark)
        (_ 'light))))))

;; And match the current preference at startup.
(me-sync-theme-to-system)

;;; * Version Control

(use-package magit
  :bind (("C-x g" . magit-status)
         ("C-x M-g" . magit-dispatch))
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))

(use-package forge
  :after magit
  :custom
  (forge-add-default-bindings t))

;; To use Forge with GitLab:
;; 1. Create a personal access token at GitLab -> Settings -> Access Tokens
;;    with scopes: api, read_user, read_repository
;; 2. Add to ~/.authinfo.gpg or ~/.authinfo:
;;    machine gitlab.com login YOUR_USERNAME^forge password YOUR_TOKEN

;;; * AI

;; Coding agents, plus the `eat' terminal they run in.  Extracted to
;; lisp/ai-conf.el to keep init.el manageable.
(use-package ai-conf
  :straight nil
  :load-path "~/.config/emacs/lisp")

;;; * Key logger

(open-dribble-file
 (file-name-concat me-keylog (format-time-string "key-%FT%H%M%S.log")))

;; Post-process the dribble files with scripts/keyfreq.py.

;;; * Command logger

;; Which commands do I actually run, and do I reach them through a key or
;; through `M-x'?  `cmdfreq-show' answers both.
(use-package cmdfreq
  :straight nil
  :load-path "~/.config/emacs/lisp"
  :custom
  (cmdfreq-file (file-name-concat me-emacs-data-dir "cmdfreq.eld"))
  :config
  (cmdfreq-mode))

;;; * Server

(use-package server
  :config
  (unless (server-running-p) (server-start)))

;;; init.el ends here
