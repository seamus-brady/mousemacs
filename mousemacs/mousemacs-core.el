;;; -*- lexical-binding: t -*-

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Load mousemacs core functionality
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(require 'mousemacs-custom)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Changes for package loading
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq package-enable-at-startup nil) ; tells emacs not to load any packages before starting up
;; the following lines tell emacs where on the internet to look up
;; for new packages.
(require 'package)
(dolist (archive mousemacs-package-archives)
  (unless (assoc (car archive) package-archives)
    (add-to-list 'package-archives archive t)))

(unless (>= emacs-major-version 27)
  (package-initialize)) ; guess what this one does ?

;; Bootstrap `use-package'
(unless (package-installed-p 'use-package) ; unless it is already installed
  (package-refresh-contents) ; updage packages archive
  (package-install 'use-package)) ; and install the most recent version of use-package

(require 'use-package)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Help keep ~/.emacs.d clean
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; move all config and data files to seperate dirs
;; (these must be set before no-littering is loaded to take effect)
;; (a config that loads Mousemacs can set them first to use its own)
(defvar no-littering-etc-directory
  (expand-file-name "config/" user-emacs-directory))
(defvar no-littering-var-directory
  (expand-file-name "data/" user-emacs-directory))

(use-package no-littering :ensure t)
;; recovery copies (auto-save) go in var/auto-save/, not next to files
(when (fboundp 'no-littering-theme-backups)
  (no-littering-theme-backups))


;; exclude the config/data dirs from recentf
(require 'recentf)
(add-to-list 'recentf-exclude no-littering-var-directory)
(add-to-list 'recentf-exclude no-littering-etc-directory)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Emacs async function - run things in the background
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package async
  :ensure t)

(async-bytecomp-package-mode 1)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Set auto-compile mode
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package auto-compile :ensure t)

(setq load-prefer-newer t)
(unless (>= emacs-major-version 27)
  (package-initialize))
(require 'auto-compile)
(auto-compile-on-load-mode)
(auto-compile-on-save-mode)

;; suppress auto-compile buffers
(setq auto-compile-display-buffer nil)
(setq auto-compile-mode-line-counter t)

;; hide compilation buffers on finish compiling
(add-hook 'compilation-finish-functions (lambda (buf _strg) (kill-buffer buf)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Reset Emacs!!
;;; Assorted configurations that deal with core Emacs functionality
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; answer y/n instead of yes/no
(if (boundp 'use-short-answers)
    (setq use-short-answers t)          ; Emacs 28+
  (fset 'yes-or-no-p 'y-or-n-p))

(setq
 ;; auto-save keeps a recovery copy of unsaved changes (in
 ;; var/auto-save/, not next to your files), so a crash or a frozen
 ;; Emacs doesn't lose them: File > Recover Unsaved Changes
 auto-save-default t
 backup-inhibited t
 confirm-nonexistent-file-or-buffer nil
 create-lockfiles nil
 mouse-wheel-progressive-speed nil)

;; Allow 20MB of memory (instead of 0.76MB default) before calling
;; garbage collection. This means GC runs less often, which speeds
;; up some operations
(setq gc-cons-threshold 20000000)

;; mru file menu
(recentf-mode t)
(setq recentf-max-menu-items 25)

;; don't load elpa files in recentf
(add-to-list 'recentf-exclude
             (concat user-emacs-directory
                     (convert-standard-filename "elpa/")))

(add-to-list 'recentf-exclude
             (concat user-emacs-directory
                     (convert-standard-filename "var/")))
(add-to-list 'recentf-exclude
             (concat user-emacs-directory
			(convert-standard-filename "etc/")))

;; turn off bleeps!
(setq visible-bell 1)

;; Prevent the bell from ringing all the time.
(defcustom mode-line-bell-string "ding" ; "♪"
  "Message displayed in mode-line by `mode-line-bell' function."
  :group 'user)
(defcustom mode-line-bell-delay 0.1
  "Number of seconds `mode-line-bell' displays its message."
  :group 'user)

;; turn off bell internal variables
(defvar mode-line-bell-cached-string nil)
(defvar mode-line-bell-propertized-string nil)

;; Briefly display a highlighted message in the mode-line.
(defun mode-line-bell ()
  (unless (equal mode-line-bell-string mode-line-bell-cached-string)
    (setq mode-line-bell-propertized-string
          (propertize
           (concat
            (propertize
             "x"
             'display
             `(space :align-to (- right ,(string-width mode-line-bell-string))))
            mode-line-bell-string)
           'face '(:background "black")))
    (setq mode-line-bell-cached-string mode-line-bell-string))
  (message mode-line-bell-propertized-string)
  (sit-for mode-line-bell-delay)
  (message ""))

;; mode line bell instead
(setq ring-bell-function 'mode-line-bell)

;; set utf8 everywhere
(setq utf-translate-cjk-mode nil) ; disable CJK coding/encoding (Chinese/Japanese/Korean characters)
(set-language-environment 'utf-8)
(set-keyboard-coding-system 'utf-8-mac) ; For old Carbon emacs on OS X only
(setq locale-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(unless (eq system-type 'windows-nt)
  (set-selection-coding-system 'utf-8))
(prefer-coding-system 'utf-8)

 ;; set bar cursor
(setq-default cursor-type 'bar)

;; set default mode for new buffers to text
(setq-default major-mode 'text-mode)

;: toggle wrapping text at the 80th character
(setq-default fill-column 80)

; hide splash screen
(setq inhibit-startup-message t)

;; turn off scratch buffer message
(setq initial-scratch-message "")

;; show parens mode all the time
(show-paren-mode 1)

;; Disable tab indentation
(setq-default indent-tabs-mode nil)

;; Remove trailing whitespace before save.
(add-hook 'before-save-hook 'delete-trailing-whitespace)

;; Typed text will replace a highlighted region
(delete-selection-mode 1)

;; By default, backspace on Emacs turns a tab character into a set of spaces
;; & deletes one. This sets backspace to delete 1 character instead of 1 column.
(global-set-key (kbd "DEL") 'backward-delete-char)

;; Enable `downcase-region' and `upcase-region'
(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)

;; line numbers
(global-display-line-numbers-mode 1) ;; Enable line numbers globally


;; reload a file if changed in external program
(global-auto-revert-mode t)

;; change frame title to full path
(setq frame-title-format
      '((:eval (if (buffer-file-name)
                   (abbreviate-file-name (buffer-file-name))
                 "%b"))))

;; turn on word wrap globally
(global-visual-line-mode t)

;; start with a maximised window
(add-to-list 'default-frame-alist '(fullscreen . maximized))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; GUI Hooks here
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar gui-mode-hook nil
  "Hook for when Emacs is executed with a GUI/Windowing system.")

(defun gui-mode-initialize ()
  (when (display-graphic-p)
    (run-hooks 'gui-mode-hook)))

(with-eval-after-load "init"
  (gui-mode-initialize))

;;; When Emacs is configured to use a gui, File->Open File will pop up
;;; a file selection dialog if `use-dialog-box' is set to t.
(setq use-dialog-box t)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Mouse related changes here.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; scroll one line at a time (less "jumpy" than defaults)
;;(setq mouse-wheel-scroll-amount '(1 ((shift) . 1))) ;; one line at a time
(setq mouse-wheel-progressive-speed nil) ;; don't accelerate scrolling
(setq mouse-wheel-follow-mouse 't) ;; scroll window under mouse
(setq scroll-step 3) ;; keyboard scroll a few lines at a time

;; turn on standard copy/paste behaviour
(cua-mode t)

;; Don't tabify after rectangle commands
(setq cua-auto-tabify-rectangles nil)

;; No region when it is not highlighted
(transient-mark-mode t)

;; Standard Windows behaviour
(setq cua-keep-region-after-copy t)

;; turn off mouse mode that interfere
(setq mouse-yank-at-point nil)
(setq mouse-drag-copy-region nil)
(setq x-select-enable-primary nil)
(setq x-select-enable-clipboard t)
(setq select-active-regions t)

;; turn off middle mouse button
(global-set-key (kbd "<mouse-2>") nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Changes related to buffers.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; create new empty buffer
(defun new-empty-buffer ()
  "Opens a new empty buffer."
  (interactive)
  (let ((buf (generate-new-buffer "Untitled")))
    (switch-to-buffer buf)
    (normal-mode 1)
    (display-line-numbers-mode 1) 
    (put 'buffer-offer-save 'permanent-local t)
    (setq buffer-offer-save t)))

;; prompt if non-file buffer has changes before killing
(defun mousemacs-kill-buffer-ask ()
  "If the buffer being killed has `buffer-offer-save' set and is
modified, prompt before closing it."
  (or (not (and buffer-offer-save (buffer-modified-p)))
      (yes-or-no-p (format "Buffer %s isn't saved. Close it anyway? "
                           (buffer-name)))))

(add-hook 'kill-buffer-query-functions #'mousemacs-kill-buffer-ask)

;; close all other buffers
(defun kill-other-buffers ()
      "Kill all other buffers."
      (interactive)
      (mapc 'kill-buffer (delq (current-buffer) (buffer-list))))

(defvar mousemacs-start-page-function #'new-untitled-buffer
  "What to show at start-up when no file is open: a function.
The welcome page (mousemacs-welcome.el) sets it.")

;; close the scratch buffer on startup
(defun daisymacs-close-scratch ()
  (kill-buffer "*scratch*")
  (if (not (delq nil (mapcar 'buffer-file-name (buffer-list))))
      (funcall mousemacs-start-page-function)))

(defun daisymacs-emacs-startup-hook ()
  (daisymacs-close-scratch))
(add-hook 'emacs-startup-hook 'daisymacs-emacs-startup-hook)

;; open a new empty buffer
(defun new-untitled-buffer ()
  "Opens a new empty buffer."
  (interactive)
  (let ((buf (generate-new-buffer "Untitled")))
    (switch-to-buffer buf)
    (normal-mode)
    (setq buffer-offer-save t)))

;; macOS ls has no --dired option, so don't ask dired to use it
(when (eq system-type 'darwin)
  (setq dired-use-ls-dired nil))

;; set initial mode to be text
(setq initial-major-mode 'text-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Autocomplete for mousemacs.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package company
  :ensure t
)

;; enable auto-complete using company
(add-hook 'after-init-hook 'global-company-mode)

(global-company-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Package undo-tree options for fancy undo
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(use-package undo-tree
  :ensure t
  :config
  (global-undo-tree-mode t))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Global spell check.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package flycheck
  :ensure t
  :init (global-flycheck-mode)
  ;; error marks in the right margin: the left one shows changed lines
  :config (setq flycheck-indication-mode 'right-fringe))

;; Changed lines: a coloured bar in the left margin next to each line
;; added, changed or deleted since the last git commit.  Click a bar
;; to see what changed there.
(use-package diff-hl
  :ensure t
  ;; GNU ELPA's copy fails its signature check on some Emacs installs
  :pin melpa
  :config
  (global-diff-hl-mode 1)
  ;; update as you type, not only when the file is saved
  (diff-hl-flydiff-mode 1)
  ;; click a bar to see the change
  (global-diff-hl-show-hunk-mouse-mode 1)
  ;; and in folders shown as lists
  (add-hook 'dired-mode-hook #'diff-hl-dired-mode))

(use-package flycheck-pos-tip
  :ensure t)

(with-eval-after-load 'flycheck
  (flycheck-pos-tip-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Highlight current line
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; display-line-numbers-mode highlights the current line number
;; itself via the `line-number-current-line' face, so no extra
;; package is needed.


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Highlight cursor position
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package beacon
  :ensure t
  :init (beacon-mode t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; An extension to the Emacs text editor that automatically pairs braces and quotes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; start electric-pair everywhere
(electric-pair-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Highlights delimiters such as parentheses according to their depth
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package rainbow-delimiters
  :ensure t)

;; turn on for programming langs
(add-hook 'prog-mode-hook #'rainbow-delimiters-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Collection of Ridiculously Useful eXtensions for Emacs
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package crux
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Very large file support for Emacs
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package vlf
  :ensure t)

(require 'vlf-setup)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Switch windows with numbers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package switch-window
  :ensure t)

(require 'switch-window)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Ivy is an interactive interface for completion in Emacs
;;; Counsel and Swiper are included here as they are related
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package ivy
  :ensure t
  :init
  (ivy-mode)
  :config
  (setq ivy-use-virtual-buffers t)
  (setq ivy-count-format "(%d/%d) ")
  ;; Ctrl-Return accepts exactly what was typed, e.g. to create a new
  ;; file whose name is a prefix of an existing one
  (define-key ivy-minibuffer-map (kbd "C-<return>") 'ivy-immediate-done))

;; add some support packages
(use-package counsel :ensure t)
(use-package swiper :ensure t)

;; install smex for sorting commands
(use-package smex
  :ensure t
  :init
  (smex-initialize))

;; show methods and code structure
(use-package imenu-anywhere :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Areas: the editor and the dock
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Every buffer has a home, so nothing pops up in a random window:
;;
;; - the editor (the main windows) holds files, Untitled buffers,
;;   folders and help, as tabs;
;; - the dock, one window at the bottom (or right: see
;;   `mousemacs-dock-side'), holds terminals and output (warnings,
;;   logs, search results), as tabs;
;; - the file explorer is on the left.
;;
;; Each area shows only its own tabs.  The dock opens when something
;; goes in it, and can be resized by dragging its edge.  Right-click a
;; tab to move it to the other area.

(defvar-local mousemacs-buffer-area nil
  "Where this buffer goes: `dock' or `editor'.
nil means decide from the kind of buffer (see `mousemacs-buffer-area').")
(put 'mousemacs-buffer-area 'permanent-local t)

(defvar-local mousemacs--docked nil
  "Non-nil once this buffer has been shown in the dock: it has a dock tab.")
(put 'mousemacs--docked 'permanent-local t)

(defvar mousemacs-dock-modes
  '(compilation-mode occur-mode xref--xref-buffer-mode messages-buffer-mode
    flycheck-error-list-mode debugger-mode comint-mode eshell-mode term-mode
    vterm-mode eat-mode)
  "Modes whose buffers go in the dock (and modes derived from them).")

(defvar mousemacs-dock-buffer-names
  '("\\`\\*Warnings\\*\\'" "\\`\\*Compile-Log\\*\\'" "\\`\\*Backtrace\\*\\'"
    "\\`\\*\\(Async \\)?Shell Command")
  "Names (regexps) of buffers that go in the dock.")

(defvar mousemacs-editor-modes
  '(dired-mode help-mode helpful-mode Info-mode Man-mode eww-mode)
  "Modes whose buffers go in the editor, besides files and Untitled.")

(defvar mousemacs-unplaced-modes
  '(completion-list-mode minibuffer-mode minibuffer-inactive-mode)
  "Modes whose buffers Emacs places itself (completion lists and the like).")

(defun mousemacs-buffer-area (buffer)
  "Where BUFFER goes: `dock', `editor', or nil for Emacs to decide.
Hidden buffers (named with a leading space) and completion lists are
left to Emacs; any other *special* buffer goes in the editor."
  (with-current-buffer buffer
    (cond
     (mousemacs-buffer-area)
     ((or (string-prefix-p " " (buffer-name))
          (apply #'derived-mode-p mousemacs-unplaced-modes))
      nil)
     ((or (apply #'derived-mode-p mousemacs-dock-modes)
          (seq-some (lambda (re) (string-match-p re (buffer-name)))
                    mousemacs-dock-buffer-names))
      'dock)
     (t 'editor))))

(defun mousemacs-window-area (window)
  "The area WINDOW belongs to: `dock', `editor', or nil (explorer,
minibuffer)."
  (cond ((window-parameter window 'mousemacs-dock) 'dock)
        ((or (window-minibuffer-p window)
             (window-parameter window 'window-side))
         nil)
        (t 'editor)))

(defun mousemacs-dock-window (&optional frame)
  "The dock's window, if it is open."
  (seq-find (lambda (w) (window-parameter w 'mousemacs-dock))
            (window-list frame 'no-mini)))

(defun mousemacs-editor-window ()
  "The selected window if it is in the editor, else the editor
window used last, or nil."
  (if (eq (mousemacs-window-area (selected-window)) 'editor)
      (selected-window)
    (car (sort (seq-filter (lambda (w) (eq (mousemacs-window-area w) 'editor))
                           (window-list nil 'no-mini))
               (lambda (a b) (> (window-use-time a) (window-use-time b)))))))

(defun mousemacs--dock-buffers ()
  "Buffers with a dock tab, most recently used first."
  (seq-filter (lambda (b)
                (and (buffer-local-value 'mousemacs--docked b)
                     (eq (mousemacs-buffer-area b) 'dock)))
              (buffer-list)))

;;; Showing buffers in their area

(defun mousemacs--editor-windows ()
  "The editor's windows, most recently used first."
  (sort (seq-filter (lambda (w) (eq (mousemacs-window-area w) 'editor))
                    (window-list nil 'no-mini))
        (lambda (a b) (> (window-use-time a) (window-use-time b)))))

(defun mousemacs-display-in-editor (buffer alist)
  "Show BUFFER in the editor: in the selected editor window, or the
one used last.  When asked for another window (\"open in other
window\"), use another editor window, splitting one if needed.  For
`display-buffer-alist'."
  (let* ((other (cdr (assq 'inhibit-same-window alist)))
         (current (mousemacs-editor-window))
         (window
          (cond
           ((and other current (eq current (selected-window)))
            (or (seq-find (lambda (w) (not (eq w current))) (mousemacs--editor-windows))
                ;; split it: side by side if there's room
                (let ((new (split-window current nil (if (>= (window-total-width current) 120)
                                                         'right 'below))))
                  (prog1 new (setq alist (cons '(window-new . t) alist))))))
           (current)
           ;; only the dock is left: make room above it
           (t (let ((dock (mousemacs-dock-window)))
                (and dock (split-window dock nil (if (eq mousemacs-dock-side 'right)
                                                     'left 'above))))))))
    (when window
      (window--display-buffer buffer window 'reuse alist))))

(defun mousemacs--dock-fraction ()
  (or (frame-parameter nil 'mousemacs-dock-size)
      (if (eq mousemacs-dock-side 'right) mousemacs-dock-width mousemacs-dock-size)))

(defun mousemacs--remember-dock-size (dock)
  "Remember DOCK's size, so it opens at that size next time."
  (let* ((right (eq mousemacs-dock-side 'right))
         (main (window-main-window))
         (total (if right (window-total-width main) (window-total-height main)))
         (size (if right (window-total-width dock) (window-total-height dock))))
    (when (> total 0)
      (set-frame-parameter nil 'mousemacs-dock-size (/ (float size) total)))))

(defun mousemacs--make-dock ()
  "Open the dock's window, empty, and return it."
  (let* ((right (eq mousemacs-dock-side 'right))
         (main (window-main-window))
         (total (if right (window-total-width main) (window-total-height main)))
         (size (max (round (* (mousemacs--dock-fraction) total))
                    (if right window-min-width window-min-height)))
         (window (split-window main (- size) (if right 'right 'below))))
    (set-window-parameter window 'mousemacs-dock t)
    window))

(defun mousemacs-display-in-dock (buffer alist)
  "Show BUFFER in the dock, opening it if needed.  For `display-buffer-alist'."
  (let ((window (or (mousemacs-dock-window) (mousemacs--make-dock))))
    (with-current-buffer buffer (setq mousemacs--docked t))
    (prog1 (window--display-buffer buffer window 'reuse alist)
      ;; showing a buffer clears the dedication: keep the dock softly
      ;; dedicated, so Emacs's own placement never borrows it
      (set-window-dedicated-p window 'mousemacs-dock)
      (mousemacs-tabs-refresh))))

(defun mousemacs--dock-buffer-p (buffer-or-name &rest _)
  (let ((buffer (get-buffer buffer-or-name)))
    (and buffer (eq (mousemacs-buffer-area buffer) 'dock))))

(defun mousemacs--editor-buffer-p (buffer-or-name &rest _)
  (let ((buffer (get-buffer buffer-or-name)))
    (and buffer (eq (mousemacs-buffer-area buffer) 'editor))))

(add-to-list 'display-buffer-alist
             '(mousemacs--editor-buffer-p
               (display-buffer-reuse-window mousemacs-display-in-editor)))
(add-to-list 'display-buffer-alist
             '(mousemacs--dock-buffer-p
               (display-buffer-reuse-window mousemacs-display-in-dock)))

;; Switching buffers (clicking a tab, opening a file from the file
;; explorer...) follows the same rules, so a file never opens in the dock
(setq switch-to-buffer-obey-display-actions t)

;; When a window's buffer is closed, show another from the same area
(defun mousemacs--other-area-p (window buffer _bury-or-kill)
  (if (eq (mousemacs-window-area window) 'dock)
      (not (and (buffer-local-value 'mousemacs--docked buffer)
                (eq (mousemacs-buffer-area buffer) 'dock)))
    (eq (mousemacs-buffer-area buffer) 'dock)))
(setq switch-to-prev-buffer-skip #'mousemacs--other-area-p)

(defun mousemacs--leave-dock (window buffer)
  "Stop showing BUFFER in dock WINDOW: show another dock tab, or close
the dock if there is none."
  (let ((next (seq-find (lambda (b) (not (eq b buffer))) (mousemacs--dock-buffers))))
    (cond (next (set-window-buffer window next))
          ((window-deletable-p window)
           (mousemacs--remember-dock-size window)
           (delete-window window)))))

(defun mousemacs--buffer-killed ()
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (when (window-parameter window 'mousemacs-dock)
      (mousemacs--leave-dock window (current-buffer)))))
(add-hook 'kill-buffer-hook #'mousemacs--buffer-killed)

;; File > Recover Unsaved Changes: get back what auto-save kept after a
;; crash or a frozen Emacs
(define-key-after menu-bar-file-menu [mousemacs-recover]
  '(menu-item "Recover Unsaved Changes..." recover-this-file
              :enable buffer-file-name
              :help "Get back unsaved changes kept by auto-save after a crash")
  'revert-buffer)

;;; The dock's commands

(defun mousemacs-dock-hide ()
  "Close the dock (its tabs stay, to show again)."
  (interactive)
  (let ((dock (mousemacs-dock-window)))
    (when dock
      (mousemacs--remember-dock-size dock)
      (if (window-deletable-p dock)
          (delete-window dock)
        ;; it fills the frame: show the editor in it instead
        (set-window-parameter dock 'mousemacs-dock nil)
        (set-window-dedicated-p dock nil)
        (switch-to-prev-buffer dock)))))

(defun mousemacs-dock-show ()
  "Open the dock, with the tab used last."
  (interactive)
  (let ((buffer (car (mousemacs--dock-buffers))))
    (if buffer
        (pop-to-buffer buffer)
      (message "The dock is empty: terminals and output (warnings, logs) open there"))))

(defun mousemacs-dock-toggle ()
  "Open or close the dock."
  (interactive)
  (if (mousemacs-dock-window) (mousemacs-dock-hide) (mousemacs-dock-show)))

(defun mousemacs-set-dock-side (side)
  "Put the dock at SIDE, `bottom' or `right', moving it if it is open."
  (let ((dock (mousemacs-dock-window)))
    (if (not dock)
        (setq mousemacs-dock-side side)
      (let ((buffer (window-buffer dock))
            (selected (eq dock (selected-window))))
        (delete-window dock)
        (setq mousemacs-dock-side side)
        (set-frame-parameter nil 'mousemacs-dock-size nil)
        (let ((window (display-buffer buffer)))
          (when selected (select-window window)))))))

(defun mousemacs-dock-at-bottom ()
  "Put the dock at the bottom."
  (interactive)
  (mousemacs-set-dock-side 'bottom))

(defun mousemacs-dock-at-right ()
  "Put the dock on the right."
  (interactive)
  (mousemacs-set-dock-side 'right))

(defun mousemacs-move-buffer (buffer area)
  "Move BUFFER to AREA, `dock' or `editor', and show it there."
  (with-current-buffer buffer
    (setq mousemacs-buffer-area area)
    (setq mousemacs--docked (eq area 'dock)))
  (dolist (window (get-buffer-window-list buffer nil t))
    (unless (eq (mousemacs-window-area window) area)
      (if (eq (mousemacs-window-area window) 'dock)
          (mousemacs--leave-dock window buffer)
        (switch-to-prev-buffer window))))
  (pop-to-buffer buffer)
  (mousemacs-tabs-refresh))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Define mousemacs windowing changes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; add window dividers
(window-divider-mode)

;; add winner mode to save window config settings
(winner-mode t)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Right click menu
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; popup-edit-menu is set up below with the mousemacs context menu


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; NeoTree file explorer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package neotree
  :ensure t
  :config
  (setq neo-window-width 45)
  ;; drag its edge to make it wider or narrower
  (setq neo-window-fixed-size nil)
  ;; auto open on current file
  (setq neo-smart-open t)
  ;; hide hidden files
  (setq-default neo-show-hidden-files nil))

;; show the file explorer at startup
;;(neotree-toggle)

(tool-bar-add-item "home" 'neotree-toggle
               'Files
               :help   "Toggle File Explorer")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Tabs for mousemacs, using the built-in tab-line-mode
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Every window shows the same set of tabs: one per file, Untitled
;; buffer or directory, in the order they were opened. Tabs can be
;; dragged to reorder them, and right-clicked for a menu.

(defvar mousemacs-tab-order nil
  "Buffers shown as tabs, in tab bar order.")

(defun mousemacs-tab-buffer-p (buffer)
  "Return non-nil if BUFFER should have a tab.
Special buffers such as *Messages* only get a tab while current."
  (let ((name (buffer-name buffer)))
    (and name
         (not (string-prefix-p " " name))
         (not (with-current-buffer buffer (derived-mode-p 'neotree-mode)))
         (or (eq buffer (current-buffer))
             (not (string-prefix-p "*" name))))))

(defun mousemacs-tab-in-area-p (buffer window)
  "Non-nil if BUFFER has a tab in WINDOW's area: the dock shows the
dock's buffers, the editor everything else."
  (if (eq (mousemacs-window-area window) 'dock)
      (and (buffer-local-value 'mousemacs--docked buffer)
           (eq (mousemacs-buffer-area buffer) 'dock))
    (and (mousemacs-tab-buffer-p buffer)
         (not (eq (mousemacs-buffer-area buffer) 'dock)))))

(defun mousemacs-tabs ()
  "Return the buffers to show as tabs, keeping their tab order.
New buffers are added at the end. Used as `tab-line-tabs-function'.
Each area (editor, dock) has its own tabs."
  ;; One order for every area: drawing the dock's tabs must not drop the
  ;; editor's from it, or they come back in most-recently-used order.
  (let* ((window (selected-window))
         (buffers (seq-filter (lambda (b) (mousemacs-tab-in-area-p b window))
                              (buffer-list))))
    (setq mousemacs-tab-order
          (append (seq-filter #'buffer-live-p mousemacs-tab-order)
                  (seq-remove (lambda (b) (memq b mousemacs-tab-order)) buffers)))
    (seq-filter (lambda (b) (memq b buffers)) mousemacs-tab-order)))

(defun mousemacs-tab-name (buffer &optional _buffers)
  "Tab label for BUFFER, with a \" + \" marker for unsaved files."
  (if (and (buffer-file-name buffer) (buffer-modified-p buffer))
      (format " + %s " (buffer-name buffer))
    (format " %s " (buffer-name buffer))))

(defun mousemacs-tabs-refresh (&rest _)
  "Redraw the tabs in every window, e.g. after a buffer is modified."
  (walk-windows (lambda (w) (set-window-parameter w 'tab-line-cache nil))
                'no-minibuf t)
  (force-mode-line-update t))

;; `first-change-hook' runs before the change is made, so mark the
;; buffer modified first so the " + " marker shows straight away.
(defun mousemacs-tabs-on-first-change ()
  (set-buffer-modified-p t)
  (mousemacs-tabs-refresh))

(add-hook 'first-change-hook #'mousemacs-tabs-on-first-change)
(add-hook 'after-save-hook #'mousemacs-tabs-refresh)
(add-hook 'after-revert-hook #'mousemacs-tabs-refresh)

(defun mousemacs-tab-at-event (event)
  "Return the buffer of the tab under mouse EVENT, or nil."
  (let* ((posn (event-start event))
         (str (posn-string posn)))
    (when str
      (get-text-property (or (cdr str) 0) 'tab (car str)))))

(defun mousemacs-tab-move (buffer target)
  "Move the tab for BUFFER to the position of the tab for TARGET."
  (let ((tabs (mousemacs-tabs)))
    (when (and (memq buffer tabs) (memq target tabs)
               (not (eq buffer target)))
      ;; moving right puts it after TARGET, moving left before it
      (let* ((right (< (seq-position tabs buffer) (seq-position tabs target)))
             (rest (delq buffer (copy-sequence mousemacs-tab-order)))
             (pos (+ (seq-position rest target) (if right 1 0))))
        (setq mousemacs-tab-order
              (append (seq-take rest pos) (list buffer) (seq-drop rest pos))))
      (mousemacs-tabs-refresh))))

(defun mousemacs-tab-drag (event)
  "Reorder tabs by dragging one onto another."
  (interactive "e")
  (let ((buffer (mousemacs-tab-at-event event))
        (target (let* ((posn (event-end event))
                       (str (posn-string posn)))
                  (when str
                    (get-text-property (or (cdr str) 0) 'tab (car str))))))
    (when (and buffer target)
      ;; in the window whose tabs were dragged, wherever focus was
      (let ((window (posn-window (event-start event))))
        (when (window-live-p window) (select-window window)))
      (mousemacs-tab-move buffer target)
      (switch-to-buffer buffer))))

;;; Tab context menu

(defvar mousemacs-tab-menu-buffer nil
  "The buffer whose tab was right-clicked.")

(defun mousemacs-tab-menu-file ()
  "File name of the right-clicked tab's buffer, if it is saved to disk."
  (let ((file (and (buffer-live-p mousemacs-tab-menu-buffer)
                   (buffer-file-name mousemacs-tab-menu-buffer))))
    (and file (file-exists-p file) file)))

(defun mousemacs-tab-close ()
  "Close the right-clicked tab."
  (interactive)
  (kill-buffer mousemacs-tab-menu-buffer))

(defun mousemacs-tab-close-others ()
  "Close every tab except the right-clicked one."
  (interactive)
  (dolist (buffer (mousemacs-tabs))
    (unless (eq buffer mousemacs-tab-menu-buffer)
      (kill-buffer buffer))))

(defun mousemacs-tab-save ()
  "Save the right-clicked tab's buffer."
  (interactive)
  (with-current-buffer mousemacs-tab-menu-buffer (save-buffer)))

(defun mousemacs-tab-save-as ()
  "Save the right-clicked tab's buffer under a new name."
  (interactive)
  (with-current-buffer mousemacs-tab-menu-buffer
    (call-interactively #'write-file)))

(defun mousemacs-tab-copy-path ()
  "Copy the full path of the right-clicked tab's file."
  (interactive)
  (kill-new (mousemacs-tab-menu-file)))

(defun mousemacs-tab-copy-dir ()
  "Copy the directory of the right-clicked tab's file."
  (interactive)
  (kill-new (file-name-directory (mousemacs-tab-menu-file))))

(defun mousemacs-tab-copy-file-name ()
  "Copy the file name of the right-clicked tab's file."
  (interactive)
  (kill-new (file-name-nondirectory (mousemacs-tab-menu-file))))

;; Reveal in Finder, or the nearest thing on other systems
(defconst mousemacs-reveal-label
  (pcase system-type
    ('darwin "Reveal in Finder")
    ('windows-nt "Show in Explorer")
    (_ "Open Containing Folder"))
  "The name of the menu item that shows a file in the system's file manager.")

(defun mousemacs--reveal-target (buffer)
  "The file or folder BUFFER shows, if it is on disk: a file's tab gives
the file, a folder's tab (dired) the folder."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((target (if (derived-mode-p 'dired-mode)
                        (expand-file-name default-directory)
                      buffer-file-name)))
        (and target (file-exists-p target) target)))))

(defun mousemacs-reveal (target)
  "Show TARGET, a file or folder, in the system's file manager.
On a Mac it is selected in Finder, on Windows in Explorer; elsewhere
the folder it is in opens."
  (let ((target (directory-file-name (expand-file-name target))))
    (pcase system-type
      ('darwin (call-process "open" nil 0 nil "-R" target))
      ('windows-nt
       (call-process "explorer" nil 0 nil
                     (concat "/select," (subst-char-in-string ?/ ?\\ target))))
      (_
       (unless (executable-find "xdg-open")
         (user-error "Can't open a file manager: xdg-open isn't installed"))
       (call-process "xdg-open" nil 0 nil
                     (if (file-directory-p target)
                         target
                       (file-name-directory target)))))))

(defun mousemacs-tab-reveal ()
  "Show the right-clicked tab's file in the system's file manager."
  (interactive)
  (mousemacs-reveal (or (mousemacs--reveal-target mousemacs-tab-menu-buffer)
                        (user-error "This tab isn't saved to disk"))))

(defun mousemacs-reveal-this-file ()
  "Show this buffer's file in the system's file manager."
  (interactive)
  (mousemacs-reveal (or (mousemacs--reveal-target (current-buffer))
                        (user-error "This isn't saved to disk"))))

;; File > Reveal in Finder (Show in Explorer, Open Containing Folder)
(define-key-after menu-bar-file-menu [mousemacs-reveal]
  `(menu-item ,(concat mousemacs-reveal-label) mousemacs-reveal-this-file
              :enable (mousemacs--reveal-target (current-buffer))
              :help "Show this file in the system's file manager")
  'revert-buffer)

(defun mousemacs-tab-renamable-p ()
  "Non-nil if the right-clicked tab can be renamed: not a file's tab,
whose name is the file's."
  (and (buffer-live-p mousemacs-tab-menu-buffer)
       (not (buffer-file-name mousemacs-tab-menu-buffer))
       (not (with-current-buffer mousemacs-tab-menu-buffer
              (derived-mode-p 'dired-mode)))))

(defun mousemacs-tab-rename (name)
  "Rename the right-clicked tab to NAME."
  (interactive
   (list (read-string "Rename tab to: "
                      (buffer-name mousemacs-tab-menu-buffer))))
  (unless (string-empty-p (string-trim name))
    (with-current-buffer mousemacs-tab-menu-buffer
      (rename-buffer (string-trim name) t))
    (mousemacs-tabs-refresh)))

(defun mousemacs-tab-menu ()
  "Menu shown when right-clicking a tab."
  `(,(buffer-name mousemacs-tab-menu-buffer)
    ["Close Tab" mousemacs-tab-close]
    ["Close All Other Tabs" mousemacs-tab-close-others]
    ["Rename Tab..." mousemacs-tab-rename
     :active (mousemacs-tab-renamable-p)]
    "--"
    ["Save" mousemacs-tab-save]
    ["Save As" mousemacs-tab-save-as]
    "--"
    ["New Empty Tab" new-empty-buffer]
    "--"
    ["Open File" menu-find-file-existing]
    "--"
    ["Copy Full Path to Clipboard" mousemacs-tab-copy-path
     :active (mousemacs-tab-menu-file)]
    ["Copy Directory Path" mousemacs-tab-copy-dir
     :active (mousemacs-tab-menu-file)]
    ["Copy File Name" mousemacs-tab-copy-file-name
     :active (mousemacs-tab-menu-file)]
    [,mousemacs-reveal-label mousemacs-tab-reveal
     :active (mousemacs--reveal-target mousemacs-tab-menu-buffer)]
    "--"
    ["Split Window Top/Bottom" mousemacs-split-window-below]
    ["Split Window Left/Right" mousemacs-split-window-right]
    ["View Only Current Window" mousemacs-only-window]
    "--"
    ["Move to Dock" mousemacs-tab-move-to-dock
     :visible (not (eq (mousemacs-buffer-area mousemacs-tab-menu-buffer) 'dock))]
    ["Move to Editor" mousemacs-tab-move-to-editor
     :visible (eq (mousemacs-buffer-area mousemacs-tab-menu-buffer) 'dock)]
    ["Show/Hide Dock" mousemacs-dock-toggle]
    "--"
    ["Open Emacs Shell" shell]
    "--"
    ["Toggle File Explorer" neotree-toggle]
    "--"
    ["Open Buffer List" buffer-menu]))

(defun mousemacs-tab-move-to-dock ()
  "Move the right-clicked tab to the dock."
  (interactive)
  (mousemacs-move-buffer mousemacs-tab-menu-buffer 'dock))

(defun mousemacs-tab-move-to-editor ()
  "Move the right-clicked tab to the editor."
  (interactive)
  (mousemacs-move-buffer mousemacs-tab-menu-buffer 'editor))

(defun mousemacs-tab-context-menu (event)
  "Pop up the mousemacs menu for the tab under mouse EVENT.
The tab's window is selected first, so window items such as Split
Window act on it."
  (interactive "e")
  (let ((buffer (mousemacs-tab-at-event event))
        (window (posn-window (event-start event))))
    (when buffer
      (setq mousemacs-tab-menu-buffer buffer)
      (when (window-live-p window)
        (select-window window))
      (popup-menu (mousemacs-tab-menu) event))))

;;; Window commands that work when the file explorer is selected

;; The file explorer is a side window: Emacs won't split it or make
;; it the only window.  These act on the last-used file window instead.

(defun mousemacs-main-window ()
  "The selected window, or the last-used other window if the selected
one is a side window such as the file explorer."
  (let ((window (selected-window)))
    (if (not (window-parameter window 'window-side))
        window
      (or (car (sort (seq-remove (lambda (w) (window-parameter w 'window-side))
                                 (window-list nil 'no-mini))
                     (lambda (a b) (> (window-use-time a) (window-use-time b)))))
          window))))

(defun mousemacs-only-window ()
  "Show only the current window (closes the file explorer and the dock
too; Show/Hide Dock brings the dock back, with its tabs)."
  (interactive)
  (let ((window (mousemacs-main-window))
        (dock (mousemacs-dock-window)))
    (when (and dock (not (eq dock window)))
      (mousemacs--remember-dock-size dock))
    (delete-other-windows window)))

(defun mousemacs-split-window-below ()
  "Split the current window into top and bottom."
  (interactive)
  (select-window (mousemacs-main-window))
  (split-window-below))

(defun mousemacs-split-window-right ()
  "Split the current window into left and right."
  (interactive)
  (select-window (mousemacs-main-window))
  (split-window-right))

;; everywhere: the menus (including Emacs's own File menu) and keys
(global-set-key [remap delete-other-windows] #'mousemacs-only-window)
(global-set-key [remap split-window-below] #'mousemacs-split-window-below)
(global-set-key [remap split-window-right] #'mousemacs-split-window-right)

;;; Turn the tabs on

(require 'tab-line)

(setq tab-line-tabs-function #'mousemacs-tabs
      tab-line-tab-name-function #'mousemacs-tab-name
      ;; the close button really closes the buffer, like the menu item
      tab-line-close-tab-function 'kill-buffer
      ;; the "+" button opens a new Untitled buffer
      tab-line-new-tab-choice #'new-empty-buffer)

(add-to-list 'tab-line-exclude-modes 'neotree-mode)

(define-key tab-line-tab-map [tab-line down-mouse-3] #'mousemacs-tab-context-menu)
(define-key tab-line-tab-map [tab-line drag-mouse-1] #'mousemacs-tab-drag)

(global-tab-line-mode 1)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Set up some whitespace defaults.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; add show whitespace-mode - used in context menu
(use-package whitespace :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Define mousemacs context menu.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(use-package popup-edit-menu
        :ensure t
        :config
        (global-set-key [mouse-3] (popup-edit-menu-stub)))

;; NeoTree menu
(easy-menu-add-item nil '("edit") ["---" nil t])
(easy-menu-add-item nil '("edit") (list
        "File Explorer"
        ["Toggle On/Off" neotree-toggle ]
        ["Open in Current File Directory" neotree-find ]
        ["Toggle Show Hidden Files" neotree-hidden-file-toggle ]
        ["Minimise / Maximise" neotree-stretch-toggle ]
        ["Refresh" neotree-refresh ]))

;; Window menu
(easy-menu-add-item nil '("edit") (list
        "Window"
        ["Split Window Top/Bottom" mousemacs-split-window-below]
        ["Split Window Left/Right" mousemacs-split-window-right]
        ["View Only Current Window" mousemacs-only-window]
        ["Close Current Window" delete-window]
        ["Close Current Window (and Buffer)" kill-buffer-and-window]
        "--"
        ["Show/Hide Dock" mousemacs-dock-toggle]
        ["Dock at the Bottom" mousemacs-dock-at-bottom
         :style radio :selected (eq mousemacs-dock-side 'bottom)]
        ["Dock on the Right" mousemacs-dock-at-right
         :style radio :selected (eq mousemacs-dock-side 'right)]))

;; Buffer menu
(easy-menu-add-item nil '("edit") (list
        "Buffer Tools"
        ["Buffer List" buffer-menu]
        ["Recent File List" recentf-open-files ]))

;; Code tools
(easy-menu-add-item nil '("edit") (list
        "Coding Utilities"
        ["Toggle Visual Line Mode" visual-line-mode]
        ["Toggle Truncate Lines Mode" toggle-truncate-lines]
        ["Toggle Show Whitespace Chars" whitespace-mode ]))


;; Text Size: menu items, not a scroll or key binding, so nothing
;; fights the system's own screen zoom or a keyboard remapper
(defun mousemacs-text-bigger ()
  "Make the text in this buffer bigger."
  (interactive)
  (text-scale-increase 1))

(defun mousemacs-text-smaller ()
  "Make the text in this buffer smaller."
  (interactive)
  (text-scale-decrease 1))

(defun mousemacs-text-normal ()
  "Put the text in this buffer back to its normal size."
  (interactive)
  (text-scale-set 0))

(easy-menu-add-item nil '("edit") (list
        "Text Size"
        ["Bigger Text" mousemacs-text-bigger]
        ["Smaller Text" mousemacs-text-smaller]
        ["Normal Size" mousemacs-text-normal
         :active (and (boundp 'text-scale-mode-amount)
                      (/= text-scale-mode-amount 0))]))

;; Emacs Tools menu
(easy-menu-add-item nil '("edit") (list
        "Emacs Tools"
        ["Emacs Web Browser" eww ]))

;; end
(easy-menu-add-item nil '("edit") ["---" nil ])


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Better key setting display
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; which-key is built in from Emacs 30
(if (>= emacs-major-version 30)
    (which-key-mode)
  (use-package which-key
    :ensure t
    :init
    (which-key-mode)))

(provide 'mousemacs-core)
