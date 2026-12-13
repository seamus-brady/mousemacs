;;; mousemacs-spelling.el --- Spelling, fixed with a right-click  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Misspelt words are underlined as you type: in text, and in the
;; comments and strings of code.  Right-click one and choose Fix
;; Spelling... for a menu of suggestions (or to add the word to your
;; dictionary).  Edit > Check Spelling turns it on or off.
;;
;; Emacs's own flyspell does the checking, with a spelling program:
;; aspell, hunspell or enchant.  None comes with macOS or Windows; if
;; none is installed, turning spelling on says how to get one.

;;; Code:

(require 'mousemacs-custom)
(require 'mousemacs-code)               ; `mousemacs--click-position'
(require 'flyspell)

(defcustom mousemacs-spelling t
  "Non-nil to underline misspelt words: in text, and in code's comments
and strings.  Needs a spelling program (aspell, hunspell or enchant)."
  :type 'boolean
  :group 'mousemacs)

(defvar mousemacs-spelling-programs '("aspell" "hunspell" "enchant-2")
  "Spelling programs to use, the first one installed.")

;; quiet: no "Checking..." messages
(setq flyspell-issue-message-flag nil
      flyspell-issue-welcome-flag nil)

(defun mousemacs-spelling-program ()
  "The spelling program to use, or nil if none is installed."
  (seq-find #'executable-find mousemacs-spelling-programs))

(defun mousemacs--spelling-on-p ()
  (and mousemacs-spelling (mousemacs-spelling-program) t))

(defun mousemacs--spell-check-buffer (&optional off)
  "Check spelling in this buffer as it suits it, or stop with OFF."
  (cond
   ((or off (not (mousemacs--spelling-on-p)))
    (when (bound-and-true-p flyspell-mode) (flyspell-mode -1)))
   ((derived-mode-p 'prog-mode) (flyspell-prog-mode))
   ((derived-mode-p 'text-mode) (flyspell-mode 1))))

(defun mousemacs--spelling-hook ()
  (when (mousemacs--spelling-on-p)
    (setq ispell-program-name (mousemacs-spelling-program))
    (mousemacs--spell-check-buffer)))

(add-hook 'text-mode-hook #'mousemacs--spelling-hook)
(add-hook 'prog-mode-hook #'mousemacs--spelling-hook)

(defun mousemacs-toggle-spelling ()
  "Turn spelling on or off, in every buffer (saved)."
  (interactive)
  (if (and (not mousemacs-spelling) (not (mousemacs-spelling-program)))
      (message "%s" (mousemacs--spelling-help))
    (customize-save-variable 'mousemacs-spelling (not mousemacs-spelling))
    (when mousemacs-spelling
      (setq ispell-program-name (mousemacs-spelling-program)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (or (derived-mode-p 'text-mode) (derived-mode-p 'prog-mode))
          (mousemacs--spell-check-buffer (not mousemacs-spelling)))))
    (message "Spelling %s" (if mousemacs-spelling "on" "off"))))

(defun mousemacs--spelling-help ()
  (concat "Spelling needs a spelling program: "
          (pcase system-type
            ('darwin "install aspell with Homebrew (brew install aspell)")
            ('windows-nt "install hunspell, e.g. with MSYS2 (pacman -S mingw-w64-x86_64-hunspell)")
            (_ "install aspell (e.g. sudo apt install aspell aspell-en)"))
          ", then restart Emacs"))

(defun mousemacs--misspelt-at (pos)
  "Non-nil if a misspelt word is underlined at POS."
  (seq-find #'flyspell-overlay-p (overlays-at pos)))

(defun mousemacs--misspelt-at-click-p ()
  "Non-nil if the menu was opened by a click on a misspelt word (or,
opened otherwise, the cursor is on one)."
  (and (bound-and-true-p flyspell-mode)
       (let ((click (mousemacs--click-position)))
         (if click
             (with-current-buffer (window-buffer (car click))
               (mousemacs--misspelt-at (cdr click)))
           (mousemacs--misspelt-at (point))))))

(defun mousemacs-fix-spelling ()
  "Show suggestions for the misspelt word clicked (or at the cursor),
to replace it with, or to add it to your dictionary."
  (interactive)
  (let ((event (and (mousemacs--click-position) last-nonmenu-event)))
    (mousemacs--go-to-click)
    (if (mousemacs--misspelt-at (point))
        (flyspell-correct-word-before-point event (point))
      (message "Right-click an underlined word to fix its spelling"))))

;; right-click (the Edit menu): Fix Spelling... first, on a misspelt word
(define-key menu-bar-edit-menu [mousemacs-spelling-separator]
  '(menu-item "--" nil :visible (mousemacs--misspelt-at-click-p)))
(define-key menu-bar-edit-menu [mousemacs-fix-spelling]
  '(menu-item "Fix Spelling..." mousemacs-fix-spelling
              :visible (mousemacs--misspelt-at-click-p)
              :help "Suggestions for this word"))

;; Edit > Check Spelling
(define-key-after menu-bar-edit-menu [mousemacs-toggle-spelling]
  '(menu-item "Check Spelling" mousemacs-toggle-spelling
              :button (:toggle . (mousemacs--spelling-on-p))
              :help "Underline misspelt words (in code: comments and strings)")
  'spell)

(provide 'mousemacs-spelling)

;;; mousemacs-spelling.el ends here
