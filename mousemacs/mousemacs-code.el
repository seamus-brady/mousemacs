;;; mousemacs-code.el --- Go to Definition, from a right-click  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Right-click a name in code for:
;;
;; - Go to Definition: where it is defined (several places: a list in
;;   the dock, to click);
;; - Find References: everywhere it is used, in the project;
;; - Go Back: back to where you were before the last jump.
;;
;; Emacs's own `xref' does the finding.  A language server (eglot) or a
;; mode that knows its language (Emacs Lisp) is used when there is
;; one; otherwise dumb-jump searches the project's text, which needs no
;; set-up (it searches the file's folder when there's no project).

;;; Code:

(require 'xref)
(require 'project)

(use-package dumb-jump
  :ensure t
  :init
  ;; after any backend a mode adds, before etags (which asks for a TAGS file)
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
  :config
  ;; outside a project, search the file's folder, not the home folder
  (setq dumb-jump-default-project "."))

(defun mousemacs--click-position ()
  "Where the click that opened the menu was, as (WINDOW . POSITION), or
nil if the menu wasn't opened by a click on text."
  (let ((event last-nonmenu-event))
    (when (and (consp event) (mouse-event-p event))
      (let* ((posn (event-start event))
             (window (posn-window posn))
             (pos (posn-point posn)))
        (when (and (windowp window) (window-live-p window)
                   (integer-or-marker-p pos) (null (posn-area posn)))
          (cons window pos))))))

(defun mousemacs--go-to-click ()
  "Put the cursor where the menu was opened, if it was by a click."
  (let ((click (mousemacs--click-position)))
    (when click
      (select-window (car click))
      (goto-char (cdr click)))))

(defun mousemacs--identifier-at-point ()
  "The name at the cursor, as the current xref backend sees it, or nil."
  (let ((backend (xref-find-backend)))
    (and backend (xref-backend-identifier-at-point backend))))

(defun mousemacs-go-to-definition ()
  "Go to the definition of the name clicked (or at the cursor)."
  (interactive)
  (mousemacs--go-to-click)
  (let ((name (mousemacs--identifier-at-point)))
    (if name
        (xref-find-definitions name)
      (message "Right-click a name to go to its definition"))))

(defun mousemacs-find-references ()
  "List the places that use the name clicked (or at the cursor)."
  (interactive)
  (mousemacs--go-to-click)
  (let ((name (mousemacs--identifier-at-point)))
    (cond
     ((not name) (message "Right-click a name to find where it's used"))
     ;; dumb-jump only finds uses in this file: search the project
     ((eq (xref-find-backend) 'dumb-jump)
      (let ((root (project-root (project-current))))
        (xref-show-xrefs (lambda () (xref-references-in-directory name root)) nil)))
     (t (xref-find-references name)))))

(defun mousemacs-go-back ()
  "Go back to where you were before the last Go to Definition."
  (interactive)
  (if (fboundp 'xref-go-back)
      (xref-go-back)
    (with-no-warnings (xref-pop-marker-stack))))

(defun mousemacs--code-buffer-p ()
  (derived-mode-p 'prog-mode))

(defun mousemacs--can-go-back-p ()
  (if (fboundp 'xref-marker-stack-empty-p)
      (not (xref-marker-stack-empty-p))
    t))

;; right-click (the Edit menu): at the top, in code.  `define-key'
;; puts each new item first, so they are added bottom to top.
(define-key menu-bar-edit-menu [mousemacs-code-separator]
  '(menu-item "--" nil :visible (mousemacs--code-buffer-p)))
(define-key menu-bar-edit-menu [mousemacs-go-back]
  '(menu-item "Go Back" mousemacs-go-back
              :visible (mousemacs--code-buffer-p)
              :enable (mousemacs--can-go-back-p)
              :help "Back to where you were before the last jump"))
(define-key menu-bar-edit-menu [mousemacs-find-references]
  ;; references are searched for in a project
  '(menu-item "Find References" mousemacs-find-references
              :visible (and (mousemacs--code-buffer-p) (project-current))
              :help "List the places that use the name clicked"))
(define-key menu-bar-edit-menu [mousemacs-go-to-definition]
  '(menu-item "Go to Definition" mousemacs-go-to-definition
              :visible (mousemacs--code-buffer-p)
              :help "Go to where the name clicked is defined"))

(provide 'mousemacs-code)

;;; mousemacs-code.el ends here
