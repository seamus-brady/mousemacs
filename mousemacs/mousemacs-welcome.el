;;; mousemacs-welcome.el --- The welcome page  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; When Emacs starts with no file to open, a Welcome tab shows buttons
;; to start (New File, Open File..., Open Folder...), the files opened
;; recently, and a few tips.  Help > Welcome shows it again; its "Show
;; this at start-up" box turns it off (`mousemacs-welcome').
;;
;; A config built on Mousemacs can add its own sections: a function on
;; `mousemacs-welcome-sections' inserts one (with
;; `mousemacs-welcome-heading' and `mousemacs-welcome-button'), and
;; `mousemacs-welcome-title' names the page.

;;; Code:

(require 'mousemacs-custom)
(require 'recentf)

(defcustom mousemacs-welcome t
  "Non-nil to show the welcome page at start-up when no file is open."
  :type 'boolean
  :group 'mousemacs)

(defvar mousemacs-welcome-title "Mousemacs"
  "The name at the top of the welcome page.")

(defvar mousemacs-welcome-sections nil
  "Functions that each insert a section of the welcome page, after
the recent files.  See `mousemacs-welcome-heading' and
`mousemacs-welcome-button'.")

(defvar mousemacs-welcome-recent-count 10
  "How many recent files the welcome page lists.")

(defvar mousemacs-welcome-buffer "Welcome")

(defface mousemacs-welcome-title
  '((t :inherit default :height 2.0 :weight bold))
  "The welcome page's title."
  :group 'mousemacs)

(defface mousemacs-welcome-heading
  '((t :inherit default :height 1.2 :weight bold))
  "The welcome page's headings."
  :group 'mousemacs)

(defface mousemacs-welcome-dim
  '((t :inherit shadow))
  "Quieter text on the welcome page."
  :group 'mousemacs)

(defun mousemacs-welcome-heading (text)
  "Insert a heading, TEXT, on the welcome page."
  (insert "\n  " (propertize text 'face 'mousemacs-welcome-heading) "\n\n"))

(defun mousemacs-welcome-button (label action &optional help)
  "Insert a button, LABEL, that calls ACTION (a command, called
interactively, or a function of no arguments) when clicked."
  (insert-text-button
   label
   'action (lambda (_button)
             (if (commandp action) (call-interactively action) (funcall action)))
   'follow-link t
   'help-echo (or help (concat "Click: " label))
   'face 'button))

(defun mousemacs-welcome-dim (text)
  (insert (propertize text 'face 'mousemacs-welcome-dim)))

(defun mousemacs-welcome-open-folder ()
  "Choose a folder and show it in the file explorer."
  (interactive)
  (let ((dir (read-directory-name "Open folder: " nil nil t)))
    (neotree-dir dir)))

(defun mousemacs--welcome-recent ()
  (mousemacs-welcome-heading "Recent")
  (let ((files (seq-take (seq-filter #'file-exists-p (bound-and-true-p recentf-list))
                         mousemacs-welcome-recent-count)))
    (if (null files)
        (mousemacs-welcome-dim "  Nothing yet.\n")
      (let ((width (apply #'max (mapcar (lambda (f) (length (file-name-nondirectory f))) files))))
	(dolist (file files)
          (insert "  ")
          (let ((file file))
            (mousemacs-welcome-button (file-name-nondirectory file)
                                      (lambda () (find-file file))
                                      (concat "Open " (abbreviate-file-name file))))
          (insert (make-string (- (+ width 3) (length (file-name-nondirectory file))) ?\s))
          (mousemacs-welcome-dim (abbreviate-file-name (file-name-directory file)))
          (insert "\n"))))))

(defun mousemacs--welcome-tips ()
  (mousemacs-welcome-heading "Tips")
  (dolist (tip '("Right-click anywhere for a menu: in code it can go to a definition, on an underlined word it fixes the spelling."
                 "Right-click a tab to close, rename or move it; drag tabs to reorder them."
                 "The dock below holds terminals and output.  Drag its edge to resize it."
                 "Ctrl-Tab moves between tabs, Ctrl-E shows the file explorer."))
    (insert "  • ")
    (let ((start (point)))
      (insert tip "\n")
      (let ((fill-prefix "    ") (fill-column 76))
        (fill-region start (point))))))

(defun mousemacs--welcome-footer ()
  (insert "\n\n  ")
  (mousemacs-welcome-button (if mousemacs-welcome "[x] Show this at start-up" "[ ] Show this at start-up")
                            #'mousemacs-welcome-toggle
                            "Show the welcome page when Emacs starts with no file open")
  (insert "\n"))

(define-derived-mode mousemacs-welcome-mode special-mode "Welcome"
  "The welcome page."
  (setq-local cursor-type nil)
  (setq truncate-lines t))

(defun mousemacs-welcome-refresh ()
  "Redraw the welcome page."
  (let ((buffer (get-buffer mousemacs-welcome-buffer)))
    (when buffer
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert "\n  " (propertize mousemacs-welcome-title 'face 'mousemacs-welcome-title) "\n\n  ")
          (mousemacs-welcome-button "New File" #'new-empty-buffer "A new, empty file (Ctrl-N)")
          (insert "    ")
          (mousemacs-welcome-button "Open File..." #'menu-find-file-existing "Open a file (Ctrl-O)")
          (insert "    ")
          (mousemacs-welcome-button "Open Folder..." #'mousemacs-welcome-open-folder
                                    "Show a folder in the file explorer")
          (insert "\n")
          (mousemacs--welcome-recent)
          (dolist (section mousemacs-welcome-sections)
            (condition-case err
                (funcall section)
              (error (insert (format "\n  (%s: %s)\n" section (error-message-string err))))))
          (mousemacs--welcome-tips)
          (mousemacs--welcome-footer)
          (goto-char (point-min)))))))

(defun mousemacs-welcome ()
  "Show the welcome page."
  (interactive)
  (let ((buffer (get-buffer-create mousemacs-welcome-buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'mousemacs-welcome-mode) (mousemacs-welcome-mode)))
    (mousemacs-welcome-refresh)
    (switch-to-buffer buffer)))

(defun mousemacs-welcome-toggle ()
  "Turn showing the welcome page at start-up on or off (saved)."
  (interactive)
  (customize-save-variable 'mousemacs-welcome (not mousemacs-welcome))
  (mousemacs-welcome-refresh)
  (message "The welcome page %s show at start-up" (if mousemacs-welcome "will" "won't")))

(defun mousemacs--start-page ()
  "At start-up, with no file open: the welcome page, or an Untitled tab."
  (if mousemacs-welcome (mousemacs-welcome) (new-untitled-buffer)))
(setq mousemacs-start-page-function #'mousemacs--start-page)

;; Help > Welcome
(define-key menu-bar-help-menu [mousemacs-welcome]
	    '(menu-item "Welcome" mousemacs-welcome :help "Show the welcome page"))

(provide 'mousemacs-welcome)

;;; mousemacs-welcome.el ends here
